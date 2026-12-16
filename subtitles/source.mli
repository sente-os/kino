(** Where a container's bytes are read from: a file, or a string in tests. *)

type t

val make : length:int -> (at:int -> len:int -> string) -> t
(** [make ~length fetch] reads the [length] bytes [fetch ~at ~len] gives: the
    [len] bytes at [at], or fewer only where they end. Small reads are served
    from a window of the bytes around them, so that many near each other cost
    one fetch. Used by one thread at a time. *)

val of_string : string -> t
val length : t -> int

val read : t -> at:int -> len:int -> string
(** The [len] bytes at [at], fewer where they end, and none outside them. *)
