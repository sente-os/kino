(** One TCP connection to an AirPlay device, over which HTTP's and RTSP's
    messages go, one answered before the next is asked: in the clear until
    {!encrypt}, sealed after. *)

type t

type message = {
  start : string;  (** The request line, or the status line. *)
  headers : (string * string) list;
  body : string;
}

type error =
  [ `Connection_closed
  | `Connection_malformed of string
  | `Connection_tampered
  | `Connection_timeout
  | `Connection_refused of int * string
    (** The status of an answer outside 200 to 299, and its reason. *) ]

val error_to_string : [< error ] -> string
val create : mono_clock:_ Eio.Time.Mono.t -> _ Eio.Flow.two_way -> t

val encrypt : t -> write_key:string -> read_key:string -> unit
(** From now on, what is written and read is sealed with these keys. *)

val request :
  t ->
  ?protocol:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  ?timeout:Mtime.Span.t ->
  string ->
  string ->
  (message, [> error ]) result
(** [request t meth target] sends a request and waits for its answer, which must
    have a status from 200 to 299. [protocol] is ["HTTP/1.1"] unless given;
    [timeout] 10 seconds. After a timeout the connection is not used again:
    whatever it was in the middle of is lost. *)

val status : message -> int option
(** The status of an answer. *)

val header : string -> message -> string option
(** The value of a header, whatever the case of its name. *)

val next_request : t -> (message, [> error ]) result
(** Waits for a request from the other end, on a connection where it asks. *)

val answer : t -> message -> (string * string) list -> (unit, [> error ]) result
(** Answers a request with 200 OK, these headers and no body. *)
