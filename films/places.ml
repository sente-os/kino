type t = (string * Mtime.Span.t) list

let empty = []
let most = 500

let find t path =
  List.find_map (fun (p, at) -> if String.equal p path then Some at else None) t

(* Within a minute of its start there is nothing to come back to, and past
   nineteen parts in twenty what is left is the credits. A film that does
   not say how long it is has no such end. *)
let near_an_end ~position ~duration =
  let ns = Mtime.Span.to_uint64_ns in
  let at = ns position and whole = ns duration in
  Int64.unsigned_compare at (ns Mtime.Span.min) < 0
  || (not (Int64.equal whole 0L))
     && Int64.unsigned_compare (Int64.mul at 20L) (Int64.mul whole 19L) >= 0

let keep t path ~position ~duration =
  let others = List.filter (fun (p, _) -> not (String.equal p path)) t in
  let kept =
    if near_an_end ~position ~duration then others
    else (path, position) :: others
  in
  List.filteri (fun i _ -> i < most) kept

(* A line is the place in nanoseconds, a tab, then the path, which may hold
   a tab of its own but never a line's end. *)
let to_string t =
  t
  |> List.filter (fun (p, _) -> not (String.contains p '\n'))
  |> List.map (fun (p, at) ->
      Printf.sprintf "%Lu\t%s\n" (Mtime.Span.to_uint64_ns at) p)
  |> String.concat ""

let is_digit c = Char.(compare c '0' >= 0 && compare c '9' <= 0)

let line l =
  match String.index_opt l '\t' with
  | None -> None
  | Some tab -> (
      let number = String.sub l 0 tab in
      let path = String.sub l (tab + 1) (String.length l - tab - 1) in
      if String.equal number "" || not (String.for_all is_digit number) then
        None
      else
        match Int64.of_string_opt ("0u" ^ number) with
        | None -> None
        | Some ns -> Some (path, Mtime.Span.of_uint64_ns ns))

let of_string s =
  String.split_on_char '\n' s
  |> List.filter_map line
  |> List.filteri (fun i _ -> i < most)
