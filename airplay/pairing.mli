(** Pairing with an AirPlay device as HomeKit pairs: once with the PIN the
    device shows, which leaves each side the other's long-term key, then on
    every connection a verification that proves both, from which that
    connection's keys are made. *)

type keys
(** What this program keeps of a device it is paired with: its own identifier
    and secret key, and the device's identifier and public key. *)

val keys_to_string : keys -> string

val keys_of_string : string -> keys option
(** Reads what {!keys_to_string} wrote. *)

val device_id : keys -> string
(** The identifier the device gave in pairing. *)

type error =
  [ Connection.error
  | Plist.error
  | `Pairing_refused of string
    (** The device answered with an error: its words, such as a wrong PIN. *)
  | `Pairing_forged
    (** A signature or a sealed message the device sent failed its check. *)
  | `Pairing_malformed of string ]

val error_to_string : [< error ] -> string

type pin_requested

val request_pin : Connection.t -> (pin_requested, [> error ]) result
(** Asks the device to show a PIN, and starts pairing. *)

val finish :
  Connection.t -> pin_requested -> pin:string -> (keys, [> error ]) result
(** Finishes pairing with the PIN the device shows. *)

type session = { write_key : string; read_key : string }
(** The keys of one channel, as this side uses them. *)

type verified

val verify : Connection.t -> keys -> (verified, [> error ]) result
(** Proves to the device who this side is, and that it is the device paired
    with, then encrypts the connection. *)

val channel_keys :
  verified -> salt:string -> write:string -> read:string -> session
(** The keys of another channel of the verified session, made with its salt and
    the words for its two directions. *)
