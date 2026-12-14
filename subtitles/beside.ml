type format = Subrip | Webvtt | Ass

type file = {
  name : string;
  format : format;
  language : string option;
  note : string option;
}

let format_of_extension = function
  | ".srt" -> Some Subrip
  | ".vtt" -> Some Webvtt
  | ".ass" | ".ssa" -> Some Ass
  | _ -> None

let letters s =
  String.for_all (function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) s

(* ISO 639's two or three letters, maybe with a region, as BCP 47 writes it:
   [en], [rus], [pt-BR]. *)
let language_like part =
  match
    String.split_on_char '-' (String.map (function '_' -> '-' | c -> c) part)
  with
  | [ language ] ->
      letters language
      && String.length language <= 3
      && String.length language >= 2
  | [ language; region ] ->
      letters language
      && String.length language >= 2
      && String.length language <= 3
      && String.length region >= 2
      && String.length region <= 4
  | _ -> false

let of_name ~film name =
  let stem = Filename.remove_extension name in
  let lower = String.lowercase_ascii stem in
  match
    format_of_extension (String.lowercase_ascii (Filename.extension name))
  with
  | None -> None
  | Some format ->
      if String.equal lower film then
        Some { name; format; language = None; note = None }
      else
        let prefix = film ^ "." in
        let n = String.length prefix in
        if
          String.length lower <= n
          || not (String.equal (String.sub lower 0 n) prefix)
        then None
        else
          let parts =
            List.filter
              (fun p -> not (String.equal p ""))
              (String.split_on_char '.'
                 (String.sub stem n (String.length stem - n)))
          in
          let language, rest =
            match List.find_index language_like parts with
            | Some i ->
                ( List.find_opt language_like parts,
                  List.filteri (fun j _ -> j <> i) parts )
            | None -> (None, parts)
          in
          let note =
            match rest with [] -> None | rest -> Some (String.concat " " rest)
          in
          Some { name; format; language; note }

let find ~film names =
  let film = String.lowercase_ascii (Filename.remove_extension film) in
  List.sort
    (fun (a : file) b -> String.compare a.name b.name)
    (List.filter_map (of_name ~film) names)

let digits s =
  String.length s > 0 && String.for_all (fun c -> c >= '0' && c <= '9') s

let number s = if digits s then int_of_string_opt s else None

(* [h:mm:ss.fff], the hours left out in WebVTT, a comma in SubRip and
   hundredths in ASS. *)
let time s =
  let fraction f =
    if String.length f = 0 || String.length f > 3 || not (digits f) then None
    else number (f ^ String.make (3 - String.length f) '0')
  in
  let seconds s =
    match
      String.split_on_char '.' (String.map (function ',' -> '.' | c -> c) s)
    with
    | [ whole; f ] -> (
        match (number whole, fraction f) with
        | Some w, Some f -> Some ((w * 1000) + f)
        | _ -> None)
    | [ whole ] -> Option.map (fun w -> w * 1000) (number whole)
    | _ -> None
  in
  let ms =
    match String.split_on_char ':' (String.trim s) with
    | [ h; m; s ] -> (
        match (number h, number m, seconds s) with
        | Some h, Some m, Some s -> Some ((((h * 60) + m) * 60_000) + s)
        | _ -> None)
    | [ m; s ] -> (
        match (number m, seconds s) with
        | Some m, Some s -> Some ((m * 60_000) + s)
        | _ -> None)
    | _ -> None
  in
  Option.map (fun n -> Mtime.Span.(n * ms)) ms

let arrow line =
  let n = String.length line in
  let rec find i =
    if i + 3 > n then None
    else if String.equal (String.sub line i 3) "-->" then Some i
    else find (i + 1)
  in
  find 0

(* A timing line, [start --> stop], what follows the stop being WebVTT's
   settings. *)
let timing line =
  match arrow line with
  | None -> None
  | Some i -> (
      let after =
        String.trim (String.sub line (i + 3) (String.length line - i - 3))
      in
      let stop =
        match
          String.split_on_char ' '
            (String.map (function '\t' -> ' ' | c -> c) after)
        with
        | first :: _ -> first
        | [] -> after
      in
      match (time (String.sub line 0 i), time stop) with
      | Some start, Some stop -> Some (start, stop)
      | _ -> None)

let lines s =
  List.map
    (fun l ->
      if String.length l > 0 && l.[String.length l - 1] = '\r' then
        String.sub l 0 (String.length l - 1)
      else l)
    (String.split_on_char '\n' (Encoding.to_utf_8 s))

(* A cue's text runs until a blank line, its next timing line, or the number
   such a line has before it, as files without blank lines put it. *)
let read_timed s =
  let rec cues found = function
    | [] -> List.rev found
    | line :: rest -> (
        match (arrow line, timing line) with
        | None, _ -> cues found rest
        | Some _, None -> cues found (skip rest)
        | Some _, Some (start, stop) ->
            let text, rest = text [] rest in
            let cue : Cues.cue =
              { start; stop; text = Text.of_markup (String.concat "\n" text) }
            in
            cues (cue :: found) rest)
  and skip = function
    | [] -> []
    | line :: rest ->
        if String.equal (String.trim line) "" then rest else skip rest
  and text taken = function
    | [] -> (List.rev taken, [])
    | line :: rest as all -> (
        if String.equal (String.trim line) "" || Option.is_some (arrow line)
        then (List.rev taken, all)
        else
          match rest with
          | next :: _
            when digits (String.trim line) && Option.is_some (timing next) ->
              (List.rev taken, all)
          | _ -> text (line :: taken) rest)
  in
  cues [] (lines s)

(* ASS's [Format] line says which field of a [Dialogue] is which; its text is
   the last, commas and all. *)
let read_ass s =
  let split n s =
    let rec go n from found =
      if n <= 1 then
        List.rev (String.sub s from (String.length s - from) :: found)
      else
        match String.index_from_opt s from ',' with
        | Some i -> go (n - 1) (i + 1) (String.sub s from (i - from) :: found)
        | None -> List.rev (String.sub s from (String.length s - from) :: found)
    in
    go n 0 []
  in
  let field name fields = List.find_index (String.equal name) fields in
  let after prefix line =
    let n = String.length prefix in
    if String.length line >= n && String.equal (String.sub line 0 n) prefix then
      Some (String.trim (String.sub line n (String.length line - n)))
    else None
  in
  let default =
    [
      "layer";
      "start";
      "end";
      "style";
      "name";
      "marginl";
      "marginr";
      "marginv";
      "effect";
      "text";
    ]
  in
  let rec go ~events fields found = function
    | [] -> List.rev found
    | line :: rest -> (
        let line = String.trim line in
        if String.length line > 0 && line.[0] = '[' then
          go
            ~events:(String.equal (String.lowercase_ascii line) "[events]")
            fields found rest
        else if not events then go ~events fields found rest
        else
          match (after "Format:" line, after "Dialogue:" line) with
          | Some format, _ ->
              let fields =
                List.map
                  (fun f -> String.lowercase_ascii (String.trim f))
                  (String.split_on_char ',' format)
              in
              go ~events fields found rest
          | None, Some dialogue -> (
              let values =
                Array.of_list (split (List.length fields) dialogue)
              in
              let value name =
                match field name fields with
                | Some i when i < Array.length values -> Some values.(i)
                | Some _ | None -> None
              in
              match
                ( Option.bind (value "start") time,
                  Option.bind (value "end") time,
                  value "text" )
              with
              | Some start, Some stop, Some text ->
                  go ~events fields
                    ({ Cues.start; stop; text = Text.of_ass text } :: found)
                    rest
              | _ -> go ~events fields found rest)
          | None, None -> go ~events fields found rest)
  in
  go ~events:false default [] (lines s)

let read format s =
  match format with Subrip | Webvtt -> read_timed s | Ass -> read_ass s
