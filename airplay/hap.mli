(** The cryptography of HomeKit's pairing, which AirPlay's is: keys derived by
    HKDF-SHA-512, messages sealed by ChaCha20-Poly1305. *)

val derive : salt:string -> info:string -> string -> string
(** [derive ~salt ~info secret] is 32 bytes of HKDF-SHA-512 (RFC 5869). *)

val seal : key:string -> label:string -> string -> string
(** Encrypts a pairing message under a nonce of 8 bytes, such as ["PS-Msg05"],
    with the tag after it. *)

val unseal : key:string -> label:string -> string -> string option
(** [None] when the message is not what [seal] made with the same key and label.
*)

(** The two directions of an encrypted connection: frames of at most 1024 bytes,
    each with its length before it, numbered from 0 in each direction (HomeKit
    Accessory Protocol, 6.5.2). *)
module Channel : sig
  type t

  val create : write_key:string -> read_key:string -> t

  val write : t -> string -> string
  (** The frames that carry these bytes. *)

  val header_size : int
  (** The bytes before a frame's payload. *)

  val payload_size : string -> int
  (** The bytes of payload and tag that follow a frame's [header_size] bytes
      given here. *)

  val read : t -> header:string -> string -> string option
  (** A frame's bytes, or [None] when its tag is wrong: it was not sent by
      whoever holds the keys, or one before it was lost. *)
end
