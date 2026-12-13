type t = (string * Mtime.Span.t) list

let empty = []
let most = 500
let find _ _ = None
let keep t _ ~position:_ ~duration:_ = t
let to_string _ = ""
let of_string _ = []
