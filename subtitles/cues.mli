(** A track's subtitles, each shown from its start until its stop. *)

type cue = {
  start : Mtime.Span.t;  (** From the film's start. *)
  stop : Mtime.Span.t;  (** When it is gone. *)
  text : Text.t;
}

type t

val empty : t

val of_list : cue list -> t
(** In any order. A cue that stops before it starts, or says nothing, is left
    out. *)

val add : t -> cue list -> t
(** With these too, as {!of_list} takes them. *)

val at : t -> Mtime.Span.t -> cue list
(** Those shown then, the one that started first first. *)

val count : t -> int
