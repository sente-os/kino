(** Apple's binary property lists, [bplist00], which AirPlay's requests and
    answers carry. *)

type t =
  | Bool of bool
  | Int of int
  | Real of float
  | Date of Ptime.t
  | String of string  (** UTF-8. *)
  | Data of string
  | Array of t list
  | Dict of (string * t) list

val encode : t -> string

type error = [ `Plist_malformed of string ]

val error_to_string : error -> string

val decode : string -> (t, [> error ]) result
(** Refuses what is not a binary property list, an object that refers to itself,
    and an integer wider than OCaml's. *)

val member : string -> t -> t option
(** The value of a key of a [Dict]. *)

val number : t -> float option
(** An [Int] or a [Real] as a float. *)
