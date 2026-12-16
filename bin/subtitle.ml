(* A film's subtitles: its own, read from its file, and those in files beside
   it. Every function here blocks on the disk, so it is called on a thread of
   its own. *)

module S = Subtitles

type container = Matroska of S.Matroska.t | Mp4 of S.Mp4.t
type source = Inside of S.Track.t | Beside of S.Beside.file

type choice = {
  source : source;
  language : string option;
  name : string option;
  default : bool;
}

type found = {
  path : string;
  container : container option;
  choices : choice list;
}

type loading =
  | Whole of choice
  | Walking of S.Matroska.t * S.Track.t * S.Matroska.place

(* So many clusters a step, a few minutes of a film, so that its first
   subtitles are shown before its last are read. *)
let clusters_a_step = 64

(* A file of subtitles is small; a larger one is not one. *)
let largest_beside = 16 * 1024 * 1024

let with_source path f =
  match Unix.openfile path [ O_RDONLY; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> None
  | fd ->
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          let length = Int64.to_int (Unix.LargeFile.fstat fd).st_size in
          let fetch ~at ~len =
            let b = Bytes.create len in
            let rec fill got =
              if got >= len then got
              else
                match Unix.read fd b got (len - got) with
                | 0 -> got
                | n -> fill (got + n)
            in
            match Unix.LargeFile.lseek fd (Int64.of_int at) SEEK_SET with
            | (_ : int64) -> Bytes.sub_string b 0 (fill 0)
            | exception Unix.Unix_error _ -> ""
          in
          match f (S.Source.make ~length fetch) with
          | found -> Some found
          | exception Unix.Unix_error _ -> None)

let container_of source =
  match S.Matroska.read source with
  | Ok m -> Some (Matroska m)
  | Error Damaged -> None
  | Error Not_matroska -> (
      match S.Mp4.read source with Ok m -> Some (Mp4 m) | Error _ -> None)

let find path =
  let container = Option.join (with_source path container_of) in
  let inside =
    match container with
    | Some (Matroska m) -> S.Matroska.tracks m
    | Some (Mp4 m) -> S.Mp4.tracks m
    | None -> []
  in
  let names =
    match Sys.readdir (Filename.dirname path) with
    | names -> Array.to_list names
    | exception Sys_error _ -> []
  in
  let beside = S.Beside.find ~film:(Filename.basename path) names in
  let of_track (t : S.Track.t) =
    {
      source = Inside t;
      language = t.language;
      name = t.name;
      default = t.default;
    }
  in
  let of_file (f : S.Beside.file) =
    { source = Beside f; language = f.language; name = f.note; default = false }
  in
  {
    path;
    container;
    choices = List.map of_track inside @ List.map of_file beside;
  }

(* What a film shows unless a person chooses otherwise: the track its file
   marks so. *)
let default found = List.find_opt (fun c -> c.default) found.choices
let start choice = Whole choice

let walk found m track place =
  Option.value ~default:([], None)
    (with_source found.path (fun source ->
         let cues, next =
           S.Matroska.walk source m track place ~clusters:clusters_a_step
         in
         (cues, Option.map (fun next -> Walking (m, track, next)) next)))

let step found = function
  | Walking (m, track, place) -> walk found m track place
  | Whole { source = Beside file; _ } ->
      let path = Filename.concat (Filename.dirname found.path) file.name in
      let read ic =
        match In_channel.length ic with
        | n when Int64.compare n (Int64.of_int largest_beside) <= 0 ->
            S.Beside.read file.format (In_channel.input_all ic)
        | _ -> []
      in
      ( (match In_channel.with_open_bin path read with
        | cues -> cues
        | exception Sys_error _ -> []),
        None )
  | Whole { source = Inside track; _ } -> (
      match found.container with
      | None -> ([], None)
      | Some (Mp4 m) ->
          ( Option.value ~default:[]
              (with_source found.path (fun source -> S.Mp4.cues source m track)),
            None )
      | Some (Matroska m) -> (
          match
            Option.join
              (with_source found.path (fun source ->
                   S.Matroska.indexed source m track))
          with
          | Some cues -> (cues, None)
          | None -> (
              match S.Matroska.start m with
              | Some place -> walk found m track place
              | None -> ([], None))))
