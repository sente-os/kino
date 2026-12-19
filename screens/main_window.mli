(** Kino's window: the film, its controls and its menus, the whole screen, and
    the PIN an AirPlay device is paired by. *)

module Player := Media.Player

type player = {
  open_file : string -> unit;
  pause : bool -> unit;
  seek : Mtime.Span.t -> unit;
  set_volume : float -> unit;
  choose : Player.track -> unit;
  progress : unit -> Player.progress;
  tracks : unit -> Player.tracks;
  await : unit -> Player.event;
}
(** What plays a film, one at a time: each is {!Media.Player}'s of its name. *)

val make :
  player:player ->
  language_name:(string -> string option) ->
  sender:Cast.sender ->
  mono_clock:_ Eio.Time.Mono.t ->
  settings:_ Eio.Path.t ->
  unit ->
  unit
(** Opens the window, with no film, and starts looking for AirPlay devices. A
    track's language is named as {!Media.Language.name} does. [settings] is the
    folder the system keeps for every program's settings. *)
