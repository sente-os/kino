(** Playing the film on an AirPlay device: the device fetches it from this
    computer and decodes it itself, and the window becomes its remote. *)

module Device := Airplay.Discovery

type session = {
  state : unit -> (Airplay.Session.state, string) result;
  pause : unit -> (unit, string) result;
  resume : unit -> (unit, string) result;
  seek : Mtime.Span.t -> (unit, string) result;
}
(** A film playing on a device, as {!Airplay.Session}; an error is a sentence
    for a person. *)

type sender = {
  find : unit -> Device.device list;
      (** Asks the network, and waits for those that answer. *)
  pair :
    Device.device ->
    pin:(unit -> string) ->
    (Airplay.Pairing.keys, string) result;
      (** Has the device show a PIN, then asks [pin] for it. *)
  play :
    Device.device ->
    Airplay.Pairing.keys ->
    path:string ->
    start:Mtime.Span.t ->
    (session -> (Mtime.Span.t option, string) result) ->
    (Mtime.Span.t option, string) result;
      (** Shares the file at [path] and has the device play it from [start], for
          as long as the function it gives the session to runs; answers as that
          does, or why it could not. *)
}
(** What reaches the devices over the network. *)

type phase =
  | Off
  | Finding
  | Asking_pin of Device.device  (** Its screen shows the PIN. *)
  | Connecting of Device.device
  | Casting of {
      device : Device.device;
      position : Mtime.Span.t;
      duration : Mtime.Span.t;
      paused : bool;
    }
  | Lost of string  (** Why, for a person to read. *)

type ask = Pause | Resume | Seek of Mtime.Span.t | Stop
type t

val create :
  sender:sender -> mono_clock:_ Eio.Time.Mono.t -> settings:_ Eio.Path.t -> t
(** The keys of the devices paired with are kept in [Kino/AirPlay] in the folder
    [settings]. *)

val watch : t -> unit
(** Keeps {!devices} to those that answer, asking again as time goes. *)

val devices : t -> Device.device list
(** Those that answered last, which play video. *)

val phase : t -> phase

val is_on : t -> bool
(** Whether a device plays the film, or is about to. *)

val is_asking : t -> bool
(** Whether a device's PIN is asked for. *)

val start :
  t ->
  Device.device ->
  path:string ->
  start:Mtime.Span.t ->
  ended:(Mtime.Span.t option -> unit) ->
  unit
(** Plays the file at [path] on the device from [start], then gives [ended]
    where it stopped, or [None]. Nothing is done while {!is_on} or {!is_asking}.
*)

val ask : t -> ask -> unit
(** Asks it of the device that plays, if one does. *)

val answer_pin : t -> string -> unit
(** What the device shows, while it is asked the PIN. *)

val cancel : t -> unit
(** No PIN: the pairing fails, and that is not said, as it was wanted. *)

val forget : t -> unit
(** After {!Lost}, once its reason is read. *)
