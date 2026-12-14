(* What the window shows: the film's picture, black around it, and its
   subtitles, or words in its place; and over it, in the floating interface,
   the bar. *)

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

(* A word of a subtitle, with its run's style; [glued] where no space is
   between it and the word before, as a run's first word may be. *)
type word = { text : string; italic : bool; bold : bool; glued : bool }

let face (w : word) : Drawing.face = if w.italic then Italic else Regular

let words line =
  let rec go spaced found = function
    | [] -> List.rev found
    | (r : Subtitles.Text.run) :: rest ->
        let parts = String.split_on_char ' ' r.text in
        let _, found =
          List.fold_left
            (fun (first, found) text ->
              if String.equal text "" then (false, found)
              else
                let glued = first && not spaced in
                ( false,
                  { text; italic = r.italic; bold = r.bold; glued } :: found ))
            (true, found) parts
        in
        let ends_spaced =
          String.length r.text > 0 && r.text.[String.length r.text - 1] = ' '
        in
        go ends_spaced found rest
  in
  go true [] line

(* How far the words take across, a space between each but a glued one. *)
let across ~measure ~space words =
  List.fold_left
    (fun (sum, first) w ->
      ((sum +. measure w +. if first || w.glued then 0. else space), false))
    (0., true) words
  |> fst

(* A subtitle's lines, each broken where it is wider than [room], never
   before a glued word. *)
let wrap ~room ~measure ~space (lines : Subtitles.Text.t) =
  let break line =
    let rec go taken found = function
      | [] -> List.rev (List.rev taken :: found)
      | w :: rest ->
          let longer = List.rev (w :: taken) in
          if
            (not w.glued)
            && (not (List.is_empty taken))
            && Float.compare (across ~measure ~space longer) room > 0
          then go [ { w with glued = false } ] (List.rev taken :: found) rest
          else go (w :: taken) found rest
    in
    go [] [] (words line)
  in
  List.filter (fun l -> not (List.is_empty l)) (List.concat_map break lines)

(* White, edged in black so that it is read on a picture of any colour, as
   MediaPlayer's subtitles are; along the picture's foot, and above the bar
   where the bar floats over it. *)
let subtitles ~(picture : Drawing.rect) ~above ~em lines =
  let size =
    Float.round (Float.max em ((picture.bottom -. picture.top) *. 0.055))
  in
  let edge = Float.max 1. (Float.round (size /. 18.)) in
  let measure w = Drawing.text_width ~bold:w.bold ~face:(face w) ~size w.text in
  let space = size *. 0.28 in
  let shown =
    wrap ~room:((picture.right -. picture.left) *. 0.9) ~measure ~space lines
  in
  let step = Float.round (size *. 1.3) in
  let last = Float.min (picture.bottom -. size) above in
  let middle = (picture.left +. picture.right) /. 2. in
  let outline : Drawing.color = Faded (Rgb Color.black, 0.85) in
  let around =
    [
      (-1., -1.);
      (0., -1.);
      (1., -1.);
      (-1., 0.);
      (1., 0.);
      (-1., 1.);
      (0., 1.);
      (1., 1.);
    ]
  in
  List.concat
    (List.mapi
       (fun i words ->
         let y = last -. (Float.of_int (List.length shown - 1 - i) *. step) in
         let rec draw x first = function
           | [] -> []
           | w :: rest ->
               let x = if first || w.glued then x else x +. space in
               let text color (dx, dy) =
                 Drawing.text ~bold:w.bold ~face:(face w) color ~size
                   { x = x +. (dx *. edge); y = y +. (dy *. edge) }
                   w.text
               in
               List.map (text outline) around
               @ (text white (0., 0.) :: draw (x +. measure w) false rest)
         in
         let wide = across ~measure ~space words in
         draw (Float.round (middle -. (wide /. 2.))) true words)
       shown)

let draw ~shown ~bar ~said ({ width; height; em; _ } as size : Drawing.size) =
  let whole : Drawing.rect =
    { left = 0.; top = 0.; right = width +. 1.; bottom = height +. 1. }
  in
  let content =
    match shown with
    | Picture picture ->
        let frame =
          fitted ~width:(width +. 1.) ~height:(height +. 1.) picture
        in
        let above =
          match bar with
          | Some (_ : Bar.t) -> (Bar.layout size).frame.top -. em
          | None -> Float.infinity
        in
        Drawing.pixels picture frame :: subtitles ~picture:frame ~above ~em said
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
