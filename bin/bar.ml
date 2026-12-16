(* The bar that floats over the picture while the pointer moves, as IINA's
   does: the sound, the buttons that move through the film and those that
   take it elsewhere above; where it is, on its track, below. *)

module Drawing = Guitype.Drawing
module Color = Guitype.Color

type t = {
  playing : bool;
  position : Mtime.Span.t;
  duration : Mtime.Span.t;
  volume : float;
  full : bool;
  casting : bool;
  airplay : bool;  (** A device answers that plays it. *)
  subtitles : bool;  (** It has subtitles to choose. *)
}

(* A press elsewhere on the bar is the pointer's: on a track it moves it. *)
type control = Toggle | Back | Forward | Mute | Subtitles | Cast | Full_screen
type track = Film | Sound

let rgb red green blue : Drawing.color = Rgb (Color.rgb ~red ~green ~blue)
let white = rgb 0xf4 0xf4 0xf6

(* Dark and see-through, whatever the system's colours, as it sits on a
   picture of any. *)
let panel : Drawing.color = Faded (rgb 22 22 26, 0.78)
let edge : Drawing.color = Faded (white, 0.14)
let groove : Drawing.color = Faded (white, 0.28)
let dim : Drawing.color = Faded (white, 0.72)

(* What is lit, as AirPlay is while the film plays there. *)
let lit = rgb 0x4c 0x9a 0xff

let clock span =
  let s =
    Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns span) 1_000_000_000L)
  in
  if s >= 3600 then
    Printf.sprintf "%d:%02d:%02d" (s / 3600) (s / 60 mod 60) (s mod 60)
  else Printf.sprintf "%02d:%02d" (s / 60) (s mod 60)

let fraction ~position ~duration =
  let d = Mtime.Span.to_float_ns duration in
  if Float.compare d 0. <= 0 then 0.
  else Float.max 0. (Float.min 1. (Mtime.Span.to_float_ns position /. d))

type layout = {
  frame : Drawing.rect;
  upper : float;  (** The middle of the row of buttons. *)
  lower : float;  (** The middle of the film's track. *)
  film : Drawing.rect;  (** Its track, the height of a line. *)
  sound : Drawing.rect;
}

let layout ({ width; height; em; _ } : Drawing.size) =
  let wide = Float.round (Float.min (width -. (2. *. em)) (36. *. em)) in
  let tall = Float.round (5. *. em) in
  let left = Float.round ((width -. wide) /. 2.) in
  let bottom = Float.round (height -. (1.5 *. em)) in
  let frame : Drawing.rect =
    { left; top = bottom -. tall; right = left +. wide; bottom }
  in
  let upper = Float.round (frame.top +. (1.9 *. em))
  and lower = Float.round (frame.top +. (3.75 *. em)) in
  let line y left right : Drawing.rect =
    { left; right; top = y -. (0.6 *. em); bottom = y +. (0.6 *. em) }
  in
  {
    frame;
    upper;
    lower;
    film = line lower (left +. (5.2 *. em)) (frame.right -. (5.2 *. em));
    sound = line upper (left +. (2.9 *. em)) (left +. (7.6 *. em));
  }

(* Which track a point is on, if any. *)
let track_at size (point : Drawing.point) =
  let l = layout size in
  if Drawing.contains l.film point then Some Film
  else if Drawing.contains l.sound point then Some Sound
  else None

(* How far along a track a point is, from 0 to 1. *)
let along size track (point : Drawing.point) =
  let l = layout size in
  let r = match track with Film -> l.film | Sound -> l.sound in
  Float.max 0. (Float.min 1. ((point.x -. r.left) /. (r.right -. r.left)))

let polygon points =
  Drawing.polygon (List.map (fun (x, y) : Drawing.point -> { x; y }) points)

let triangle ink ~x ~y ~size ~forward =
  let half = size /. 2. in
  let tip = if forward then half else -.half in
  Drawing.fill ink
    (polygon [ (x -. tip, y -. half); (x +. tip, y); (x -. tip, y +. half) ])

(* Square and on whole pixels, as MediaPlayer's: a half-covered edge would
   blur. *)
let bars ink ~x ~y ~size =
  let w = Float.round (size *. 0.375) and half = size /. 2. in
  let gap = Float.round (size *. 0.25) in
  let first = Float.round (x -. w -. (gap /. 2.)) in
  List.map
    (fun left ->
      Drawing.fill ink
        (polygon
           [
             (left, y -. half);
             (left +. w, y -. half);
             (left +. w, y +. half);
             (left, y +. half);
           ]))
    [ first; first +. w +. gap ]

(* Two triangles, as a cassette's buttons have. *)
let double ink ~x ~y ~size ~forward =
  let step = size *. 0.42 in
  [
    triangle ink ~x:(x -. step) ~y ~size ~forward;
    triangle ink ~x:(x +. step) ~y ~size ~forward;
  ]

let speaker ink ~volume ({ left; top; right; bottom } : Drawing.rect) =
  let at (x, y) : Drawing.point =
    { x = left +. (x *. (right -. left)); y = top +. (y *. (bottom -. top)) }
  in
  let line points : Drawing.path =
    match List.map at points with
    | [] -> []
    | first :: rest ->
        Drawing.Move_to first :: List.map (fun p -> Drawing.Line_to p) rest
  in
  let cone =
    Drawing.polygon
      (List.map at
         [
           (0.06, 0.36);
           (0.22, 0.36);
           (0.46, 0.14);
           (0.46, 0.86);
           (0.22, 0.64);
           (0.06, 0.64);
         ])
  in
  let near = line [ (0.6, 0.34); (0.744, 0.5); (0.6, 0.66) ] in
  let far = line [ (0.72, 0.2); (0.94, 0.5); (0.72, 0.8) ] in
  let waves =
    if Float.compare volume 0. <= 0 then
      line [ (0.6, 0.36); (0.9, 0.64) ] @ line [ (0.9, 0.36); (0.6, 0.64) ]
    else if Float.compare volume 0.5 < 0 then near
    else near @ far
  in
  [ Drawing.fill ink cone; Drawing.stroke ink ~width:1.5 waves ]

(* AirPlay's: a screen, and a triangle rising into it from below. *)
let airplay ink ~x ~y ~size =
  let w = size *. 1.2 and h = size *. 0.8 in
  let top = y -. (size *. 0.55) in
  let at (x, y) : Drawing.point = { x; y } in
  [
    Drawing.stroke ink ~width:1.5
      (Drawing.Move_to (at (x -. (w *. 0.22), top +. h))
      :: List.map
           (fun p -> Drawing.Line_to (at p))
           [
             (x -. (w /. 2.), top +. h);
             (x -. (w /. 2.), top);
             (x +. (w /. 2.), top);
             (x +. (w /. 2.), top +. h);
             (x +. (w *. 0.22), top +. h);
           ]);
    Drawing.fill ink
      (polygon
         [
           (x, top +. (h *. 0.6));
           (x +. (w *. 0.3), top +. h +. (size *. 0.3));
           (x -. (w *. 0.3), top +. h +. (size *. 0.3));
         ]);
  ]

(* A speech bubble, two lines of words in it, as a film's subtitles are. *)
let bubble ink ~x ~y ~size =
  let w = size *. 1.3 and h = size *. 0.95 in
  let left = x -. (w /. 2.) and top = y -. (h *. 0.6) in
  let frame : Drawing.rect =
    { left; top; right = left +. w; bottom = top +. h }
  in
  let line ~y ~from ~until =
    Drawing.stroke ink ~width:1.5
      [
        Move_to { x = left +. (w *. from); y };
        Line_to { x = left +. (w *. until); y };
      ]
  in
  [
    Drawing.stroke ink ~width:1.5 (Drawing.rounded ~radius:(size *. 0.2) frame);
    Drawing.fill ink
      (polygon
         [
           (left +. (w *. 0.22), frame.bottom -. 0.75);
           (left +. (w *. 0.48), frame.bottom -. 0.75);
           (left +. (w *. 0.2), frame.bottom +. (h *. 0.38));
         ]);
    line ~y:(top +. (h *. 0.38)) ~from:0.24 ~until:0.76;
    line ~y:(top +. (h *. 0.66)) ~from:0.24 ~until:0.62;
  ]

(* Four corners, pointing out to fill the screen or in to leave it. *)
let corners ink ~x ~y ~size ~full =
  let half = size /. 2. and arm = size *. 0.36 in
  List.map
    (fun (dx, dy) ->
      let cx = x +. (dx *. half) and cy = y +. (dy *. half) in
      let ex, ey, cx, cy =
        if full then (-.dx, -.dy, cx -. (dx *. arm), cy -. (dy *. arm))
        else (dx, dy, cx, cy)
      in
      Drawing.stroke ink ~width:1.5
        [
          Move_to { x = cx -. (ex *. arm); y = cy };
          Line_to { x = cx; y = cy };
          Line_to { x = cx; y = cy -. (ey *. arm) };
        ])
    [ (-1., -1.); (1., -1.); (1., 1.); (-1., 1.) ]

let around ~x ~y ~em ~wide : Drawing.rect =
  {
    left = x -. (wide *. em /. 2.);
    right = x +. (wide *. em /. 2.);
    top = y -. (0.9 *. em);
    bottom = y +. (0.9 *. em);
  }

(* A track: its groove, the part behind its knob filled. *)
let track (r : Drawing.rect) ~y ~f ~knob =
  let groove_rect : Drawing.rect =
    { r with top = y -. 1.5; bottom = y +. 1.5 }
  in
  let x = r.left +. (f *. (r.right -. r.left)) in
  [
    Drawing.fill groove (Drawing.rounded ~radius:1.5 groove_rect);
    Drawing.fill white
      (Drawing.rounded ~radius:1.5 { groove_rect with right = x });
    knob x;
  ]

let draw ({ em; _ } as size : Drawing.size) b =
  let l = layout size in
  let { frame; upper; lower; _ } = l in
  let middle = Float.round ((frame.left +. frame.right) /. 2.) in
  let big = Float.round (em *. 1.25) and small = Float.round (em *. 0.85) in
  let speaker_rect =
    around ~x:(frame.left +. (1.7 *. em)) ~y:upper ~em ~wide:1.6
  in
  let full_x = frame.right -. (1.7 *. em)
  and cast_x = frame.right -. (4.1 *. em) in
  let casts = b.airplay || b.casting in
  let subtitles_x = if casts then frame.right -. (6.5 *. em) else cast_x in
  let back_x = middle -. (2.8 *. em) and forward_x = middle +. (2.8 *. em) in
  let radius = Float.round (em *. 0.7) in
  List.concat
    [
      [
        Drawing.fill panel (Drawing.rounded ~radius frame);
        Drawing.stroke edge ~width:1. (Drawing.rounded ~radius frame);
      ];
      speaker white ~volume:b.volume
        {
          left = speaker_rect.left +. (0.15 *. em);
          right = speaker_rect.right -. (0.15 *. em);
          top = upper -. (0.65 *. em);
          bottom = upper +. (0.65 *. em);
        };
      track l.sound ~y:upper ~f:b.volume ~knob:(fun x ->
          Drawing.fill white
            (Drawing.circle { x; y = upper } ~radius:(Float.round (em *. 0.42))));
      double white ~x:back_x ~y:upper ~size:small ~forward:false;
      (if b.playing then bars white ~x:middle ~y:upper ~size:big
       else
         [
           triangle white
             ~x:(middle +. (big *. 0.08))
             ~y:upper ~size:big ~forward:true;
         ]);
      double white ~x:forward_x ~y:upper ~size:small ~forward:true;
      (if casts then
         airplay
           (if b.casting then lit else white)
           ~x:cast_x ~y:upper ~size:small
       else []);
      (if b.subtitles then bubble white ~x:subtitles_x ~y:upper ~size:small
       else []);
      corners white ~x:full_x ~y:upper ~size:small ~full:b.full;
      [
        Drawing.text ~align:Left dim ~size:(em *. 0.9)
          { x = frame.left +. (1.1 *. em); y = lower +. (0.32 *. em) }
          (clock b.position);
        Drawing.text ~align:Right dim ~size:(em *. 0.9)
          { x = frame.right -. (1.1 *. em); y = lower +. (0.32 *. em) }
          (clock b.duration);
      ];
      track l.film ~y:lower
        ~f:(fraction ~position:b.position ~duration:b.duration) ~knob:(fun x ->
          Drawing.fill white
            (Drawing.rounded ~radius:1.
               {
                 left = x -. 1.5;
                 right = x +. 1.5;
                 top = lower -. (0.55 *. em);
                 bottom = lower +. (0.55 *. em);
               }));
      [
        Drawing.area speaker_rect Mute;
        Drawing.area (around ~x:back_x ~y:upper ~em ~wide:2.2) Back;
        Drawing.area (around ~x:middle ~y:upper ~em ~wide:2.4) Toggle;
        Drawing.area (around ~x:forward_x ~y:upper ~em ~wide:2.2) Forward;
        Drawing.area (around ~x:full_x ~y:upper ~em ~wide:2.) Full_screen;
      ];
      (if casts then
         [ Drawing.area (around ~x:cast_x ~y:upper ~em ~wide:2.) Cast ]
       else []);
      (if b.subtitles then
         [
           Drawing.area (around ~x:subtitles_x ~y:upper ~em ~wide:2.) Subtitles;
         ]
       else []);
    ]
