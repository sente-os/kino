(* ISO/IEC 14496-12's boxes, and 3GPP TS 26.245's timed text: a sample is
   its text's length in two bytes, then the text. *)

type error = Not_mp4 | Damaged

let error_to_string = function
  | Not_mp4 -> "It is not an MP4 file."
  | Damaged -> "Its tracks cannot be read."

type text_track = {
  track : Track.t;
  scale : int;  (** Ticks a second. *)
  tables : int * int;  (** Where its sample table's data begins and ends. *)
}

type t = text_track list
type box = { kind : string; data : int; ends : int }

(* What a file may begin with, so that a file of another kind is told from a
   damaged one. *)
let first_boxes = [ "ftyp"; "moov"; "mdat"; "free"; "skip"; "wide"; "pnot" ]

(* Ticks are read whole into a table; a larger one is not believed. *)
let most_read = 64 * 1024 * 1024

let big_endian s ~from ~len =
  let n = ref 0 in
  for i = from to from + len - 1 do
    n := (!n lsl 8) lor Char.code s.[i]
  done;
  !n

let box source at ~until =
  let s = Source.read source ~at ~len:16 in
  if String.length s < 8 then None
  else
    let size = big_endian s ~from:0 ~len:4 and kind = String.sub s 4 4 in
    let header, size =
      if size = 1 && String.length s >= 16 then (16, big_endian s ~from:8 ~len:8)
      else if size = 0 then (8, until - at)
      else (8, size)
    in
    if size < header || at + size > until then None
    else Some { kind; data = at + header; ends = at + size }

let children source (parent : box) =
  let rec go at found =
    match box source at ~until:parent.ends with
    | Some b -> go b.ends (b :: found)
    | None -> List.rev found
  in
  go parent.data []

let child source kind parent =
  List.find_opt (fun b -> String.equal b.kind kind) (children source parent)

let path source kinds parent =
  List.fold_left
    (fun box kind -> Option.bind box (child source kind))
    (Some parent) kinds

let contents source (b : box) =
  let len = b.ends - b.data in
  if len > most_read then None
  else
    let data = Source.read source ~at:b.data ~len in
    if String.length data = len then Some data else None

let field data ~at ~len =
  if at >= 0 && at + len <= String.length data then
    Some (big_endian data ~from:at ~len)
  else None

(* Three letters of ISO 639-2, five bits each from 0x60; below 0x400 it is
   one of the Macintosh's codes instead, which are not read. *)
let language packed =
  if packed < 0x400 || packed = 0x7FFF then None
  else
    let letter shift = Char.chr (((packed lsr shift) land 0x1F) + 0x60) in
    let code = String.init 3 (fun i -> letter (10 - (5 * i))) in
    if String.equal code "und" then None else Some code

let text_track source trak =
  let ( let* ) = Option.bind in
  let* tkhd = Option.bind (child source "tkhd" trak) (contents source) in
  let* version = field tkhd ~at:0 ~len:1 in
  let* flags = field tkhd ~at:1 ~len:3 in
  let* number = field tkhd ~at:(if version = 1 then 20 else 12) ~len:4 in
  let* mdia = child source "mdia" trak in
  let* mdhd = Option.bind (child source "mdhd" mdia) (contents source) in
  let* mdhd_version = field mdhd ~at:0 ~len:1 in
  let wide = mdhd_version = 1 in
  let* scale = field mdhd ~at:(if wide then 20 else 12) ~len:4 in
  let* packed = field mdhd ~at:(if wide then 32 else 20) ~len:2 in
  let* hdlr = Option.bind (child source "hdlr" mdia) (contents source) in
  let* stbl = path source [ "minf"; "stbl" ] mdia in
  let* stsd = Option.bind (child source "stsd" stbl) (contents source) in
  let handler = if String.length hdlr >= 12 then String.sub hdlr 8 4 else "" in
  let format = if String.length stsd >= 16 then String.sub stsd 12 4 else "" in
  match (handler, format) with
  | ("sbtl" | "text" | "subt"), ("tx3g" | "text")
    when scale > 0 && flags land 1 <> 0 ->
      let track : Track.t =
        {
          number;
          language = language packed;
          name = None;
          default = false;
          forced = false;
        }
      in
      Some { track; scale; tables = (stbl.data, stbl.ends) }
  | _ -> None

let read source =
  let length = Source.length source in
  match box source 0 ~until:length with
  | Some first when List.exists (String.equal first.kind) first_boxes -> (
      let rec top at found =
        match box source at ~until:length with
        | Some b -> top b.ends (b :: found)
        | None -> List.rev found
      in
      match List.find_opt (fun b -> String.equal b.kind "moov") (top 0 []) with
      | None -> Error Damaged
      | Some moov ->
          Ok
            (List.filter_map (text_track source)
               (List.filter
                  (fun b -> String.equal b.kind "trak")
                  (children source moov))))
  | Some _ -> Error Not_mp4
  | None -> if length < 8 then Error Damaged else Error Not_mp4

let tracks t = List.map (fun tt -> tt.track) t

(* A table's entries, each [width] numbers of four bytes or, with [wide],
   of eight, after its count at [count_at]. *)
let entries data ~count_at ~sizes =
  let width = List.fold_left ( + ) 0 sizes in
  match field data ~at:count_at ~len:4 with
  | Some count when count_at + 4 + (count * width) <= String.length data ->
      List.init count (fun i ->
          let at = count_at + 4 + (i * width) in
          let rec fields at = function
            | [] -> []
            | size :: rest ->
                big_endian data ~from:at ~len:size :: fields (at + size) rest
          in
          fields at sizes)
  | Some _ | None -> []

let cues source t (track : Track.t) =
  match List.find_opt (fun tt -> tt.track.number = track.number) t with
  | None -> []
  | Some tt ->
      let data, ends = tt.tables in
      let stbl = { kind = "stbl"; data; ends } in
      let table kind = Option.bind (child source kind stbl) (contents source) in
      let durations =
        match table "stts" with
        | Some d ->
            List.concat_map
              (function
                | [ count; delta ] -> List.init count (fun _ -> delta) | _ -> [])
              (entries d ~count_at:4 ~sizes:[ 4; 4 ])
        | None -> []
      in
      let sizes =
        match table "stsz" with
        | Some d -> (
            match (field d ~at:4 ~len:4, field d ~at:8 ~len:4) with
            | Some 0, Some _ -> List.concat (entries d ~count_at:8 ~sizes:[ 4 ])
            | Some size, Some count -> List.init count (fun _ -> size)
            | _ -> [])
        | None -> []
      in
      let offsets =
        match (table "stco", table "co64") with
        | Some d, _ -> List.concat (entries d ~count_at:4 ~sizes:[ 4 ])
        | None, Some d -> List.concat (entries d ~count_at:4 ~sizes:[ 8 ])
        | None, None -> []
      in
      let runs =
        match table "stsc" with
        | Some d -> entries d ~count_at:4 ~sizes:[ 4; 4; 4 ]
        | None -> []
      in
      (* Each chunk's samples, as the run its number falls in says. *)
      let per_chunk chunk =
        List.fold_left
          (fun n run ->
            match run with
            | [ first; samples; _ ] when first <= chunk -> samples
            | _ -> n)
          0 runs
      in
      (* A chunk's samples lie one after another from its offset. *)
      let rec samples chunk offsets sizes found =
        match offsets with
        | [] -> List.rev found
        | offset :: offsets ->
            let rec within at n sizes found =
              match sizes with
              | size :: rest when n > 0 ->
                  within (at + size) (n - 1) rest ((at, size) :: found)
              | _ -> (sizes, found)
            in
            let sizes, found = within offset (per_chunk chunk) sizes found in
            samples (chunk + 1) offsets sizes found
      in
      let ns ticks =
        Mtime.Span.of_uint64_ns
          (Int64.of_int (ticks * 1_000_000_000 / tt.scale))
      in
      let rec go time durations places found =
        match (durations, places) with
        | delta :: durations, (at, size) :: places ->
            let sample = Source.read source ~at ~len:size in
            let text =
              match field sample ~at:0 ~len:2 with
              | Some n when n > 0 && 2 + n <= String.length sample ->
                  Text.of_plain (Encoding.to_utf_8 (String.sub sample 2 n))
              | Some _ | None -> []
            in
            let found =
              match text with
              | [] -> found
              | text ->
                  { Cues.start = ns time; stop = ns (time + delta); text }
                  :: found
            in
            go (time + delta) durations places found
        | [], _ | _, [] -> List.rev found
      in
      go 0 durations (samples 1 offsets sizes []) []
