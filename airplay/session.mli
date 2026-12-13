(** Playing a film on an AirPlay device, an Apple TV, from a URL it fetches
    itself: nothing is decoded here. *)

type error =
  [ Pairing.error
  | `Session_malformed of string
  | `Session_unreachable of string  (** The device could not be reached. *) ]

val error_to_string : [< error ] -> string

val pair :
  net:_ Eio.Net.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  Discovery.device ->
  pin:(unit -> string) ->
  (Pairing.keys, [> error ]) result
(** Asks the device to show a PIN, then [pin ()] for what it shows. *)

type t

type state =
  | Waiting  (** Nothing is playing: the film has not started, or has ended. *)
  | Playing of {
      position : Mtime.Span.t;
      duration : Mtime.Span.t;
      paused : bool;
    }
  | Failed of string  (** The device could not play it, and says why. *)

val play :
  net:_ Eio.Net.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  now:(unit -> Ptime.t) ->
  Discovery.device ->
  Pairing.keys ->
  url:(Ipaddr.V4.t -> string) ->
  ?start:Mtime.Span.t ->
  (t -> 'a) ->
  ('a, [> error ]) result
(** [play ~net ~mono_clock ~now device keys ~url f] asks [device] to play
    [url a], where [a] is the address of this computer that reaches it, then
    runs [f] with the session, which ends when [f] returns. [now] answers the
    device's questions about the time. *)

val state : t -> (state, [> error ]) result
val pause : t -> (unit, [> error ]) result
val resume : t -> (unit, [> error ]) result

val seek : t -> Mtime.Span.t -> (unit, [> error ]) result
(** Moves to this far from the start. *)
