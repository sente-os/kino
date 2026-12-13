(** A film shared over HTTP with a device on the local network, which plays it
    by fetching it: [GET] and [HEAD], whole or by byte ranges (RFC 9110, 14),
    any number of requests on one connection. *)

val start :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  _ Eio.Path.t ->
  (Ipaddr.V4.t -> string, [> `Share_unreadable of string ]) result
(** Serves the file at this path until [sw] ends, and gives its URL from the
    address that reaches whoever asks. *)

type range = { first : int; last : int }
(** Both bytes are within the file, [first] no further than [last]. *)

val range : size:int -> string -> range option
(** The bytes a [Range] header asks of a file of [size] bytes: [None] for a
    header this server does not take, or bytes past the end. *)
