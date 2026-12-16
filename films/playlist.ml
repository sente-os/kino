type t = { films : string array; position : int }

let extensions =
  [
    "3gp";
    "avi";
    "flv";
    "m2ts";
    "m4v";
    "mkv";
    "mov";
    "mp4";
    "mpeg";
    "mpg";
    "mts";
    "ogv";
    "ts";
    "webm";
    "wmv";
  ]

let is_film name =
  match Filename.extension name with
  | "" -> false
  | dot ->
      let extension =
        String.lowercase_ascii (String.sub dot 1 (String.length dot - 1))
      in
      List.exists (String.equal extension) extensions

let is_digit c = Char.(compare c '0' >= 0 && compare c '9' <= 0)

let digits_end s i =
  let rec stop j =
    if j < String.length s && is_digit s.[j] then stop (j + 1) else j
  in
  stop i

(* A run of digits is compared as a number of any length: its leading zeros
   set aside, the longer run is the larger. *)
let compare_numbers a b =
  let significant s =
    let rec first i =
      if i < String.length s - 1 && Char.equal s.[i] '0' then first (i + 1)
      else i
    in
    let i = first 0 in
    String.sub s i (String.length s - i)
  in
  let a = significant a and b = significant b in
  match Int.compare (String.length a) (String.length b) with
  | 0 -> String.compare a b
  | c -> c

let compare_as_a_person a b =
  let la = String.length a and lb = String.length b in
  let rec from i j =
    if i >= la || j >= lb then Int.compare (la - i) (lb - j)
    else if is_digit a.[i] && is_digit b.[j] then
      let ei = digits_end a i and ej = digits_end b j in
      match
        compare_numbers (String.sub a i (ei - i)) (String.sub b j (ej - j))
      with
      | 0 -> from ei ej
      | c -> c
    else
      match
        Char.compare (Char.lowercase_ascii a.[i]) (Char.lowercase_ascii b.[j])
      with
      | 0 -> from (i + 1) (j + 1)
      | c -> c
  in
  from 0 0

(* Names a person would call equal, as "Part 2" and "part 02", still take a
   fixed place, so that a folder lists the same way each time. *)
let order a b =
  match compare_as_a_person a b with 0 -> String.compare a b | c -> c

let make ~folder ~names ~current =
  let films = List.sort order (List.filter is_film names) in
  let films =
    if List.exists (String.equal current) films then films else current :: films
  in
  let rec index i = function
    | [] -> 0
    | name :: rest ->
        if String.equal name current then i else index (i + 1) rest
  in
  {
    films = Array.of_list (List.map (Filename.concat folder) films);
    position = index 0 films;
  }

let current t = t.films.(t.position)
let films t = Array.to_list t.films
let position t = t.position

let go t position =
  if position >= 0 && position < Array.length t.films then
    Some { t with position }
  else None

let next t = go t (t.position + 1)
let previous t = go t (t.position - 1)
