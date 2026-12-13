(* What the window shows: the film's picture, black around it, or words in
   its place; and over it, in the floating interface, the bar. *)

module Drawing = Guitype.Drawing
module Color = Guitype.Color

type shown =
  | Picture of Guitype.Picture.t
  | Words of { title : string; detail : string }

let black = Guitype.Picture.make ~width:1 ~height:1 "\000\000\000\255"
let rgb red green blue : Drawing.color = Rgb (Color.rgb ~red ~green ~blue)
let white = rgb 0xf2 0xf2 0xf2
let grey = rgb 0x9a 0x9a 0x9a

let fitted ~width ~height picture : Drawing.rect =
  let across = Float.of_int (Guitype.Picture.width picture)
  and down = Float.of_int (Guitype.Picture.height picture) in
  let scale = Float.min (width /. across) (height /. down) in
  let w = Float.round (across *. scale) and h = Float.round (down *. scale) in
  let left = Float.round ((width -. w) /. 2.)
  and top = Float.round ((height -. h) /. 2.) in
  { left; top; right = left +. w; bottom = top +. h }

let draw ~shown ~bar ({ width; height; em; _ } as size : Drawing.size) =
  let whole : Drawing.rect =
    { left = 0.; top = 0.; right = width +. 1.; bottom = height +. 1. }
  in
  let content =
    match shown with
    | Picture picture ->
        [
          Drawing.pixels picture
            (fitted ~width:(width +. 1.) ~height:(height +. 1.) picture);
        ]
    | Words { title; detail } ->
        let within = Float.min (width -. (2. *. em)) (34. *. em) in
        let size = em *. 1.5 in
        let x = Float.round (width /. 2.) and y = Float.round (height /. 2.) in
        [
          Drawing.text ~align:Center ~bold:true ~within white ~size
            { x; y = y -. (size *. 0.3) }
            title;
          Drawing.text ~align:Center ~within grey ~size:em
            { x; y = y +. (size *. 0.9) }
            detail;
        ]
  in
  (Drawing.pixels black whole :: content)
  @ Option.fold ~none:[] ~some:(Bar.draw size) bar
