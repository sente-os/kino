(** The type-length-value messages of HomeKit's pairing, which AirPlay's pairing
    speaks: each item a tag, a length of one byte and a value, a value longer
    than 255 bytes split across items of the same tag. *)

type tag =
  | Method
  | Identifier
  | Salt
  | Public_key
  | Proof
  | Encrypted_data
  | State
  | Error
  | Signature
  | Flags
  | Other of int  (** A tag this program does not use, kept as it came. *)

type t = (tag * string) list
(** The items of a message, in order, each value whole. *)

val encode : t -> string

val decode : string -> (t, [ `Tlv8_truncated ]) result
(** Joins the parts of a value split across items. *)

val find : tag -> t -> string option
(** The first value of [tag]. *)
