(** The names of languages, as the system gives them. *)

val name : string -> string option
(** The name, in the person's own language, of the language of this code: an ISO
    639 code, such as [ru] or [rus], or a BCP 47 tag, such as [pt-BR]. [None]
    where the system knows none, or the code says no language, as [und] does.
    Only on Haiku. *)
