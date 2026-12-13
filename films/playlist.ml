type t = { films : string array; position : int }

let is_film _ = false
let order = String.compare

let make ~folder ~names:_ ~current =
  { films = [| Filename.concat folder current |]; position = 0 }

let current t = t.films.(t.position)
let films t = Array.to_list t.films
let position t = t.position
let next _ = None
let previous _ = None
let go _ _ = None
