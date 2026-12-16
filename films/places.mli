(** Where each film was left, so that it starts there again: kept for the films
    seen last, by their paths. *)

type t

val empty : t

val find : t -> string -> Mtime.Span.t option
(** Where the film at this path was left. *)

val keep : t -> string -> position:Mtime.Span.t -> duration:Mtime.Span.t -> t
(** Remembers where the film at this path was left; or forgets it, where it was
    left near its start or near its end, as nothing is then to come back to. It
    becomes the latest, and the oldest past {!most} are forgotten. *)

val most : int
(** How many films are remembered. *)

val to_string : t -> string

val of_string : string -> t
(** What {!to_string} wrote; a line it cannot read is left out. *)
