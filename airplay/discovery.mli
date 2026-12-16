(** Finding AirPlay devices on the local network by multicast DNS (RFC 6762),
    asked as a one-shot querier: from a port of its own, so that each device
    answers it directly and no responder of the system's is needed. *)

type device = {
  name : string;  (** As people named it, such as "Living Room". *)
  address : Ipaddr.V4.t;
  port : int;
  model : string option;  (** Such as ["AppleTV11,1"]. *)
  plays_video : bool;
      (** Its features say it plays video from a URL, as an Apple TV does and a
          HomePod does not. *)
}

val find :
  net:_ Eio.Net.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  ?wait:Mtime.Span.t ->
  unit ->
  device list
(** The devices that answer within [wait], 2 seconds unless given, each once. *)

val parse : string -> device list
(** The devices one answer describes, in full: an answer that leaves out a
    device's address or port describes none. *)
