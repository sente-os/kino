type cue = { start : Mtime.Span.t; stop : Mtime.Span.t; text : Text.t }

(* [reach.(i)] is the latest stop of [cues.(0)] to [cues.(i)], so that a walk
   back from a time ends where no earlier cue can still be shown. *)
type t = { cues : cue array; reach : Mtime.Span.t array }

let empty = { cues = [||]; reach = [||] }
let later a b = if Mtime.Span.is_longer a ~than:b then a else b

let shown (c : cue) =
  Mtime.Span.is_longer c.stop ~than:c.start && not (List.is_empty c.text)

let of_list cues =
  let cues = Array.of_list (List.filter shown cues) in
  Array.stable_sort (fun (a : cue) b -> Mtime.Span.compare a.start b.start) cues;
  let reach = Array.map (fun (c : cue) -> c.stop) cues in
  for i = 1 to Array.length reach - 1 do
    reach.(i) <- later reach.(i - 1) reach.(i)
  done;
  { cues; reach }

let add t cues = of_list (Array.to_list t.cues @ cues)
let count t = Array.length t.cues

let at t time =
  let rec last_started low high =
    if low >= high then low - 1
    else
      let mid = (low + high) / 2 in
      if Mtime.Span.is_longer t.cues.(mid).start ~than:time then
        last_started low mid
      else last_started (mid + 1) high
  in
  let rec back i found =
    if i < 0 || not (Mtime.Span.is_longer t.reach.(i) ~than:time) then found
    else
      let c = t.cues.(i) in
      back (i - 1)
        (if Mtime.Span.is_longer c.stop ~than:time then c :: found else found)
  in
  back (last_started 0 (Array.length t.cues)) []
