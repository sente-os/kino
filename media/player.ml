type handle = nativeint
type state = Idle | Opening | Playing | Ended | Failed of string
type picture = { width : int; height : int; pixels : string }

type progress = {
  state : state;
  paused : bool;
  position : Mtime.Span.t;
  duration : Mtime.Span.t;
}

external create_ : Unix.file_descr -> handle = "kino_player_create"
external open_ : handle -> string -> unit = "kino_player_open"
external stop_ : handle -> unit = "kino_player_stop"
external pause_ : handle -> bool -> unit = "kino_player_pause"
external seek_ : handle -> int -> unit = "kino_player_seek"
external volume_ : handle -> float -> unit = "kino_player_volume"

external state_ : handle -> int * string * bool * int * int
  = "kino_player_state"

external take_ : handle -> picture option = "kino_player_take"

external tracks_ : handle -> (int * bool * string * string) array * int * int
  = "kino_player_tracks"

external choose_ : handle -> bool -> int -> unit = "kino_player_choose"

type kind = Video | Audio

type track = {
  number : int;
  kind : kind;
  language : string option;
  title : string option;
}

type tracks = { all : track list; video : track option; audio : track option }

type t = {
  handle : handle;
  happened : Eio.Condition.t;
  mutable told : (state * bool) option;
}

let rec listen t readable buffer =
  Eio_unix.await_readable readable;
  ignore (Unix.read readable buffer 0 (Bytes.length buffer) : int);
  Eio.Condition.broadcast t.happened;
  listen t readable buffer

let create ~sw =
  let readable, signal = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock signal;
  (* The player is the program's to its end, as its threads may be. *)
  let t =
    { handle = create_ signal; happened = Eio.Condition.create (); told = None }
  in
  Eio.Switch.on_release sw (fun () -> stop_ t.handle);
  Eio.Fiber.fork_daemon ~sw (fun () -> listen t readable (Bytes.create 256));
  t

let span_of_us n = Mtime.Span.(Int.max 0 n * us)

let us_of_span span =
  Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns span) 1000L)

let progress t =
  let code, why, paused, position, duration = state_ t.handle in
  let state =
    match code with
    | 1 -> Opening
    | 2 -> Playing
    | 3 -> Ended
    | 4 -> Failed why
    | _ -> Idle
  in
  {
    state;
    paused;
    position = span_of_us position;
    duration = span_of_us duration;
  }

let changed t = Eio.Condition.broadcast t.happened

let open_file t path =
  open_ t.handle path;
  changed t

let stop t =
  stop_ t.handle;
  changed t

let tracks t =
  let found, video, audio = tracks_ t.handle in
  let said s = if String.equal s "" then None else Some s in
  let all =
    Array.to_list
      (Array.map
         (fun (number, is_video, language, title) ->
           {
             number;
             kind = (if is_video then Video else Audio);
             language = said language;
             title = said title;
           })
         found)
  in
  let played kind number =
    List.find_opt
      (fun (track : track) ->
        track.number = number
        &&
        match (track.kind, kind) with
        | Video, Video | Audio, Audio -> true
        | Video, Audio | Audio, Video -> false)
      all
  in
  { all; video = played Video video; audio = played Audio audio }

let choose t (track : track) =
  choose_ t.handle
    (match track.kind with Video -> true | Audio -> false)
    track.number

let pause t paused = pause_ t.handle paused
let seek t span = seek_ t.handle (us_of_span span)
let set_volume t volume = volume_ t.handle volume

type event = Picture of picture | Changed of progress

let same (a, paused_a) (b, paused_b) =
  Bool.equal paused_a paused_b
  &&
  match (a, b) with
  | Idle, Idle | Opening, Opening | Playing, Playing | Ended, Ended -> true
  | Failed a, Failed b -> String.equal a b
  | (Idle | Opening | Playing | Ended | Failed _), _ -> false

let rec await t =
  let now = progress t in
  if not (Option.equal same (Some (now.state, now.paused)) t.told) then (
    t.told <- Some (now.state, now.paused);
    Changed now)
  else
    match take_ t.handle with
    | Some picture -> Picture picture
    | None ->
        Eio.Condition.await_no_mutex t.happened;
        await t
