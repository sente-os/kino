(** A film played from a file through Haiku's Media Kit, one at a time. Its
    threads wait for no fiber, and its pictures keep time with its sound. Used
    in a program guitype runs, or another that has a [BApplication]. *)

type t

val create : sw:Eio.Switch.t -> t

type state =
  | Idle
  | Opening
  | Playing
  | Ended  (** At its end, where a {!seek} starts it again. *)
  | Failed of string  (** Why, for a person to read. *)

val open_file : t -> string -> unit
(** Plays the file at this path, in place of what was played. *)

val stop : t -> unit
val pause : t -> bool -> unit

val seek : t -> Mtime.Span.t -> unit
(** Moves to this far from the start, or to the end where it is shorter. *)

val set_volume : t -> float -> unit
(** From 0 to 1. *)

type progress = {
  state : state;
  paused : bool;
  position : Mtime.Span.t;
  duration : Mtime.Span.t;  (** Zero where the file does not say. *)
}

val progress : t -> progress

type picture = {
  width : int;
  height : int;
  pixels : string;  (** [B_RGB32]: four bytes each, row by row. *)
}

type event = Picture of picture | Changed of progress

val await : t -> event
(** The next picture, at the time it is to be shown, or how the film is when its
    state or pausing changes. One picture not awaited in time is left out. Only
    one fiber waits at a time. *)
