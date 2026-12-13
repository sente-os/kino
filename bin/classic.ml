(* The classic interface's look, beside guitype's media buttons, which are
   MediaPlayer's. *)

module Drawing = Guitype.Drawing
module Color = Guitype.Color

let black : Drawing.color = Rgb Color.black
let ink : Drawing.color = Mixed (Panel, black, 0.6)

(* Of MediaPlayer's volume. *)
let green = Color.rgb ~red:116 ~green:224 ~blue:0

(* A tool's picture is given a frame a pixel lower than its button's middle,
   so it is drawn this much higher to sit where the buttons' symbols do. *)
let lift = 1.

let raised ({ top; bottom; _ } as r : Drawing.rect) : Drawing.rect =
  { r with top = top -. lift; bottom = bottom -. lift }
