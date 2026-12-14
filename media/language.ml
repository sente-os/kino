external name_ : string -> string = "kino_language_name"

(* ISO 639-2's codes for no single language: undetermined, uncoded, several,
   and no linguistic content. *)
let none = [ "und"; "mis"; "mul"; "zxx" ]

let name code =
  let code = String.trim code in
  if String.equal code "" || List.mem (String.lowercase_ascii code) none then
    None
  else match name_ code with "" -> None | name -> Some name
