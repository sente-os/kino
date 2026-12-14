type t = {
  length : int;
  fetch : at:int -> len:int -> string;
  mutable window_at : int;
  mutable window : string;
}

(* A page: a cluster's or a block's header costs one fetch, and the next
   block's often none. *)
let window_size = 4096
let make ~length fetch = { length; fetch; window_at = 0; window = "" }

let of_string s =
  make ~length:(String.length s) (fun ~at ~len ->
      String.sub s at (Int.min len (String.length s - at)))

let length t = t.length

let read t ~at ~len =
  if at < 0 || len <= 0 || at >= t.length then ""
  else
    let len = Int.min len (t.length - at) in
    let held = at - t.window_at in
    if held >= 0 && held + len <= String.length t.window then
      String.sub t.window held len
    else if len > window_size then t.fetch ~at ~len
    else (
      t.window <- t.fetch ~at ~len:(Int.min window_size (t.length - at));
      t.window_at <- at;
      String.sub t.window 0 (Int.min len (String.length t.window)))
