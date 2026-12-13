(** The films of one folder, in the order a person would number them, and which
    of them is played. *)

type t

val is_film : string -> bool
(** Whether a file's name says it is a film, by its extension, whatever its
    case. *)

val order : string -> string -> int
(** Names as a person orders them: case aside, and a run of digits by its
    number, so ["Part 2"] comes before ["Part 10"]. *)

val make : folder:string -> names:string list -> current:string -> t
(** The films among [names], the files of [folder], with [current], a name among
    them, the one played. A [current] that is not a film's name is still played,
    first. *)

val current : t -> string
(** Its path. *)

val films : t -> string list
(** Their paths, in order. *)

val position : t -> int
(** The current one's, from 0. *)

val next : t -> t option
(** The film after, or [None] at the last. *)

val previous : t -> t option

val go : t -> int -> t option
(** The film at that position, if there is one. *)
