(** The client's half of SRP-6a over the 3072-bit group of RFC 5054 and SHA-512,
    as HomeKit's pairing uses it, encoded as Apple's devices expect: each number
    in as few bytes as it takes, but where RFC 5054 pads it to the group's
    width, in [k] and [u]. *)

type client

val client : secret:string -> client
(** [secret], the client's private value, is random bytes: 32 are enough. *)

val public : client -> string
(** [A], to send to the server. *)

type answer = {
  proof : string;  (** [M1], to send to the server. *)
  server_proof : string;  (** The [M2] an honest server answers with. *)
  session_key : string;  (** [K], from which the pairing's keys are made. *)
}

val answer :
  client ->
  user:string ->
  password:string ->
  salt:string ->
  server_public:string ->
  (answer, [> `Srp_bad_server_public ]) result
(** Refuses a server's [B] that is 0 modulo the group's prime. *)
