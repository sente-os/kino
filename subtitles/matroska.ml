(* Matroska's elements, as RFC 9559 gives them: an ID and a size, each an EBML
   variable-length integer, then the data. *)

type error = Not_matroska | Damaged

let error_to_string = function
  | Not_matroska -> "It is not a Matroska file."
  | Damaged -> "Its tracks cannot be read."

type codec = Subrip | Ass | Webvtt

type subtitles = {
  track : Track.t;
  codec : codec;
  stripped : string;  (** What header stripping took from each block. *)
}

type point = {
  number : int;
  time : int;
  cluster : int;  (** From the segment's data. *)
  relative : int option;  (** From the cluster's data. *)
  duration : int option;
}

type t = {
  segment : int;  (** Where its data begins. *)
  segment_end : int;
  scale : int;  (** Nanoseconds a tick. *)
  subtitles : subtitles list;
  points : point list;
  first_cluster : int option;
}

type place = int
type header = { id : int; data : int; size : int option }

let ebml = 0x1A45DFA3
let doc_type = 0x4282
let segment_id = 0x18538067
let seek_head = 0x114D9B74
let seek = 0x4DBB
let seek_id = 0x53AB
let seek_position = 0x53AC
let info = 0x1549A966
let timestamp_scale = 0x2AD7B1
let tracks_id = 0x1654AE6B
let track_entry = 0xAE
let track_number = 0xD7
let track_type = 0x83
let codec_id = 0x86
let language = 0x22B59C
let language_bcp47 = 0x22B59D
let name = 0x536E
let flag_enabled = 0xB9
let flag_default = 0x88
let flag_forced = 0x55AA
let content_encodings = 0x6D80
let content_encoding = 0x6240
let content_encoding_scope = 0x5032
let content_encoding_type = 0x5033
let content_compression = 0x5034
let content_comp_algo = 0x4254
let content_comp_settings = 0x4255
let cues_id = 0x1C53BB6B
let cue_point = 0xBB
let cue_time = 0xB3
let cue_track_positions = 0xB7
let cue_track = 0xF7
let cue_cluster_position = 0xF1
let cue_relative_position = 0xF0
let cue_duration = 0xB2
let cluster = 0x1F43B675
let timestamp = 0xE7
let simple_block = 0xA3
let block_group = 0xA0
let block = 0xA1
let block_duration = 0x9B
let subtitle_type = 17

(* What a cluster may hold: an element of another ID ends a cluster whose
   size is unknown. *)
let in_cluster id =
  List.mem id
    [
      timestamp; simple_block; block_group; 0xA7; 0xAB; 0xEC; 0xBF; 0x5854; 0xAF;
    ]

(* Shown for so long where a block does not say. *)
let unsaid_duration = Mtime.Span.(5 * s)

(* Tracks and Cues are read whole; a larger one is not believed. *)
let most_read = 64 * 1024 * 1024

let big_endian s ~from ~len =
  let n = ref 0 in
  for i = from to from + len - 1 do
    n := (!n lsl 8) lor Char.code s.[i]
  done;
  !n

(* Its first set bit says how long a variable-length integer is. *)
let vint_length first =
  let rec go n mask =
    if n > 8 then None
    else if first land mask <> 0 then Some n
    else go (n + 1) (mask lsr 1)
  in
  go 1 0x80

let header source at =
  let s = Source.read source ~at ~len:12 in
  let n = String.length s in
  if n < 2 then None
  else
    match vint_length (Char.code s.[0]) with
    | Some id_length when id_length <= 4 && id_length < n -> (
        let id = big_endian s ~from:0 ~len:id_length in
        match vint_length (Char.code s.[id_length]) with
        | Some size_length when id_length + size_length <= n ->
            let first = Char.code s.[id_length] land (0xFF lsr size_length) in
            let size =
              (first lsl (8 * (size_length - 1)))
              lor big_endian s ~from:(id_length + 1) ~len:(size_length - 1)
            in
            let unknown = size = (1 lsl (7 * size_length)) - 1 in
            Some
              {
                id;
                data = at + id_length + size_length;
                size = (if unknown then None else Some size);
              }
        | Some _ | None -> None)
    | Some _ | None -> None

(* The elements of a master element's data, which is whole in [s]. *)
let elements s =
  let source = Source.of_string s in
  let rec go at found =
    match header source at with
    | Some ({ size = Some size; _ } as h) when h.data + size <= String.length s
      ->
        go (h.data + size) ((h, String.sub s h.data size) :: found)
    | Some _ | None -> List.rev found
  in
  go 0 []

let uint data =
  if String.length data > 8 then None
  else Some (big_endian data ~from:0 ~len:(String.length data))

let text data =
  match String.index_opt data '\000' with
  | Some i -> String.sub data 0 i
  | None -> data

let find id children =
  List.find_map
    (fun ((h : header), data) -> if h.id = id then Some data else None)
    children

let find_all id children =
  List.filter_map
    (fun ((h : header), data) -> if h.id = id then Some data else None)
    children

let find_uint id children = Option.bind (find id children) uint

let whole source (h : header) =
  match h.size with
  | Some size when size <= most_read ->
      let data = Source.read source ~at:h.data ~len:size in
      if String.length data = size then Some data else None
  | Some _ | None -> None

let codec_of = function
  | "S_TEXT/UTF8" -> Some Subrip
  | "S_TEXT/ASS" | "S_TEXT/SSA" -> Some Ass
  | "S_TEXT/WEBVTT" -> Some Webvtt
  | _ -> None

(* Only header stripping is undone here; a track compressed otherwise, or
   encrypted, is not offered. *)
let stripped encodings =
  let each data =
    let c = elements data in
    let applies =
      Option.value (find_uint content_encoding_scope c) ~default:1 land 1 <> 0
    in
    let kind = Option.value (find_uint content_encoding_type c) ~default:0 in
    if not applies then Some ""
    else if kind <> 0 then None
    else
      match find content_compression c with
      | None -> None
      | Some compression ->
          let c = elements compression in
          if Option.value (find_uint content_comp_algo c) ~default:0 <> 3 then
            None
          else Some (Option.value (find content_comp_settings c) ~default:"")
  in
  match encodings with
  | None -> Some ""
  | Some data ->
      List.fold_left
        (fun found encoding ->
          match (found, each encoding) with
          | Some a, Some b -> Some (a ^ b)
          | _ -> None)
        (Some "")
        (find_all content_encoding (elements data))

let subtitles_of entry =
  let c = elements entry in
  let flag id ~default =
    match find_uint id c with Some n -> n <> 0 | None -> default
  in
  match
    ( find_uint track_number c,
      find_uint track_type c,
      Option.bind (Option.map text (find codec_id c)) codec_of,
      stripped (find content_encodings c) )
  with
  | Some number, Some kind, Some codec, Some stripped
    when kind = subtitle_type && flag flag_enabled ~default:true ->
      (* RFC 9559 gives [eng] where a track names no language. *)
      let language =
        match (find language_bcp47 c, find language c) with
        | Some tag, _ -> text tag
        | None, Some code -> text code
        | None, None -> "eng"
      in
      let track : Track.t =
        {
          number;
          language =
            (if String.equal language "und" then None else Some language);
          name = Option.map text (find name c);
          default = flag flag_default ~default:true;
          forced = flag flag_forced ~default:false;
        }
      in
      Some { track; codec; stripped }
  | _ -> None

let points_of cues =
  List.concat_map
    (fun point ->
      let c = elements point in
      match find_uint cue_time c with
      | None -> []
      | Some time ->
          List.filter_map
            (fun positions ->
              let p = elements positions in
              match
                (find_uint cue_track p, find_uint cue_cluster_position p)
              with
              | Some number, Some cluster ->
                  Some
                    {
                      number;
                      time;
                      cluster;
                      relative = find_uint cue_relative_position p;
                      duration = find_uint cue_duration p;
                    }
              | _ -> None)
            (find_all cue_track_positions c))
    (find_all cue_point (elements cues))

(* The segment's elements up to its first cluster; and those the seek head
   says are later, as an index written at the end is. *)
let top_level source ~segment ~segment_end =
  let rec go at found =
    if at >= segment_end then (List.rev found, None)
    else
      match header source at with
      | None -> (List.rev found, None)
      | Some h when h.id = cluster -> (List.rev found, Some at)
      | Some ({ size = Some size; _ } as h) -> go (h.data + size) (h :: found)
      | Some { size = None; _ } -> (List.rev found, None)
  in
  let before, first_cluster = go segment [] in
  let sought =
    List.concat_map
      (fun (h : header) ->
        if h.id <> seek_head then []
        else
          match whole source h with
          | None -> []
          | Some data ->
              List.filter_map
                (fun entry ->
                  let c = elements entry in
                  match (find seek_id c, find_uint seek_position c) with
                  | Some id, Some position when String.length id <= 4 ->
                      let id = big_endian id ~from:0 ~len:(String.length id) in
                      Option.map
                        (fun (h : header) -> (id, h))
                        (header source (segment + position))
                  | _ -> None)
                (find_all seek (elements data)))
      before
  in
  let element id =
    match List.find_opt (fun (h : header) -> h.id = id) before with
    | Some h -> Some h
    | None ->
        List.find_map
          (fun (sought_id, (h : header)) ->
            if sought_id = id && h.id = id then Some h else None)
          sought
  in
  (element, first_cluster)

let read source =
  match header source 0 with
  | None ->
      if Source.length source < 4 then Error Damaged else Error Not_matroska
  | Some h when h.id <> ebml -> Error Not_matroska
  | Some h -> (
      match whole source h with
      | None -> Error Damaged
      | Some data -> (
          match Option.map text (find doc_type (elements data)) with
          | Some ("matroska" | "webm") -> (
              match
                ( h.size,
                  Option.bind h.size (fun size -> header source (h.data + size))
                )
              with
              | Some _, Some s when s.id = segment_id -> (
                  let segment = s.data in
                  let segment_end =
                    match s.size with
                    | Some size ->
                        Int.min (segment + size) (Source.length source)
                    | None -> Source.length source
                  in
                  let element, first_cluster =
                    top_level source ~segment ~segment_end
                  in
                  match Option.bind (element tracks_id) (whole source) with
                  | None -> Error Damaged
                  | Some tracks ->
                      let scale =
                        Option.value ~default:1_000_000
                          (Option.bind
                             (Option.bind (element info) (whole source))
                             (fun info ->
                               find_uint timestamp_scale (elements info)))
                      in
                      let points =
                        match Option.bind (element cues_id) (whole source) with
                        | Some cues -> points_of cues
                        | None -> []
                      in
                      Ok
                        {
                          segment;
                          segment_end;
                          scale;
                          subtitles =
                            List.filter_map subtitles_of
                              (find_all track_entry (elements tracks));
                          points;
                          first_cluster;
                        })
              | _ -> Error Damaged)
          | Some _ | None -> Error Not_matroska))

let tracks t = List.map (fun s -> s.track) t.subtitles

let span t ticks =
  Mtime.Span.of_uint64_ns (Int64.of_int (Int.max 0 ticks * t.scale))

let cue t subtitles ~time ~duration payload : Cues.cue =
  let payload = subtitles.stripped ^ payload in
  let text =
    match subtitles.codec with
    | Subrip | Webvtt -> Text.of_markup payload
    | Ass -> (
        (* A block of ASS is its event's fields from ReadOrder on, its text
           ninth. *)
        let rec after commas i =
          if commas = 0 then
            Some (String.sub payload i (String.length payload - i))
          else
            match String.index_from_opt payload i ',' with
            | Some j -> after (commas - 1) (j + 1)
            | None -> None
        in
        match after 8 0 with Some text -> Text.of_ass text | None -> [])
  in
  let start = span t time in
  let stop =
    match duration with
    | Some d -> Mtime.Span.add start (span t d)
    | None -> Mtime.Span.add start unsaid_duration
  in
  { start; stop; text }

(* A block's track, its time from its cluster's and its payload, where it is
   of the track and unlaced, as subtitles are. *)
let block_of source (number : int) (h : header) =
  match h.size with
  | None -> None
  | Some size -> (
      let head = Source.read source ~at:h.data ~len:(Int.min size 11) in
      match
        if String.length head > 0 then vint_length (Char.code head.[0])
        else None
      with
      | Some l when l + 3 <= String.length head ->
          let first = Char.code head.[0] land (0xFF lsr l) in
          let track =
            (first lsl (8 * (l - 1))) lor big_endian head ~from:1 ~len:(l - 1)
          in
          let relative =
            let n = big_endian head ~from:l ~len:2 in
            if n >= 0x8000 then n - 0x10000 else n
          in
          let laced = Char.code head.[l + 2] land 0x06 <> 0 in
          if track <> number || laced then None
          else
            let payload =
              Source.read source ~at:(h.data + l + 3) ~len:(size - l - 3)
            in
            Some (relative, payload)
      | Some _ | None -> None)

(* A block group's block, and how long it is shown, which only a group
   says. *)
let group_of source number (h : header) =
  match h.size with
  | None -> None
  | Some size ->
      let rec go at found duration =
        if at >= h.data + size then Option.map (fun b -> (b, duration)) found
        else
          match header source at with
          | Some ({ size = Some s; _ } as c) ->
              if c.id = block then
                match block_of source number c with
                | None -> None
                | Some b -> go (c.data + s) (Some b) duration
              else if c.id = block_duration then
                let d = uint (Source.read source ~at:c.data ~len:s) in
                go (c.data + s) found d
              else go (c.data + s) found duration
          | Some { size = None; _ } | None ->
              Option.map (fun b -> (b, duration)) found
      in
      go h.data None None

let find_subtitles t (track : Track.t) =
  List.find_opt (fun s -> s.track.number = track.number) t.subtitles

(* A cluster's cues of the track, and where it ends. *)
let scan_cluster source t subtitles (c : header) =
  let number = subtitles.track.number in
  let ends = Option.map (fun size -> c.data + size) c.size in
  let within at =
    match ends with Some e -> at < e | None -> at < t.segment_end
  in
  let rec go at time found =
    if not (within at) then (List.rev found, at)
    else
      match header source at with
      | Some ({ size = Some size; _ } as h)
        when Option.is_some ends || in_cluster h.id ->
          let next = h.data + size in
          if h.id = timestamp then
            let read = uint (Source.read source ~at:h.data ~len:size) in
            go next (Option.value read ~default:time) found
          else if h.id = simple_block then
            match block_of source number h with
            | Some (relative, payload) ->
                let c =
                  cue t subtitles ~time:(time + relative) ~duration:None payload
                in
                go next time (c :: found)
            | None -> go next time found
          else if h.id = block_group then
            match group_of source number h with
            | Some ((relative, payload), duration) ->
                let c =
                  cue t subtitles ~time:(time + relative) ~duration payload
                in
                go next time (c :: found)
            | None -> go next time found
          else go next time found
      | Some _ | None -> (List.rev found, at)
  in
  go c.data 0 []

let walk source t track place ~clusters =
  match find_subtitles t track with
  | None -> ([], None)
  | Some subtitles ->
      let rec go at left found =
        if left <= 0 then (List.concat (List.rev found), Some at)
        else if at >= t.segment_end then (List.concat (List.rev found), None)
        else
          match header source at with
          | Some c when c.id = cluster ->
              let cues, ends = scan_cluster source t subtitles c in
              go ends (left - 1) (cues :: found)
          | Some { size = Some size; data; _ } -> go (data + size) left found
          | Some { size = None; _ } | None ->
              (List.concat (List.rev found), None)
      in
      go place clusters []

let start t = t.first_cluster

let indexed source t track =
  match
    ( find_subtitles t track,
      List.filter (fun p -> p.number = track.number) t.points )
  with
  | None, _ | _, [] -> None
  | Some subtitles, points ->
      let direct, unplaced =
        List.partition (fun p -> Option.is_some p.relative) points
      in
      let read_direct p =
        match (header source (t.segment + p.cluster), p.relative) with
        | Some c, Some relative -> (
            match header source (c.data + relative) with
            | Some h when h.id = simple_block ->
                Option.map
                  (fun (_, payload) ->
                    cue t subtitles ~time:p.time ~duration:p.duration payload)
                  (block_of source track.number h)
            | Some h when h.id = block_group ->
                Option.map
                  (fun ((_, payload), duration) ->
                    let duration =
                      Option.fold ~none:duration ~some:Option.some p.duration
                    in
                    cue t subtitles ~time:p.time ~duration payload)
                  (group_of source track.number h)
            | Some _ | None -> None)
        | _ -> None
      in
      let clusters =
        List.sort_uniq Int.compare (List.map (fun p -> p.cluster) unplaced)
      in
      let scanned =
        List.concat_map
          (fun position ->
            match header source (t.segment + position) with
            | Some c when c.id = cluster ->
                fst (scan_cluster source t subtitles c)
            | Some _ | None -> [])
          clusters
      in
      Some (List.filter_map read_direct direct @ scanned)
