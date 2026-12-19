module R = Guitype.Reactive
module App = Guitype.App
module Device = Airplay.Discovery
module Session = Airplay.Session

let src = Logs.Src.create "kino.airplay" ~doc:"Kino, on an AirPlay device"

module L = (val Logs.src_log src : Logs.LOG)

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

type session = {
  state : unit -> (Session.state, string) result;
  pause : unit -> (unit, string) result;
  resume : unit -> (unit, string) result;
  seek : Mtime.Span.t -> (unit, string) result;
}

type sender = {
  find : unit -> Device.device list;
  pair :
    Device.device ->
    pin:(unit -> string) ->
    (Airplay.Pairing.keys, string) result;
  play :
    Device.device ->
    Airplay.Pairing.keys ->
    path:string ->
    start:Mtime.Span.t ->
    (session -> (Mtime.Span.t option, string) result) ->
    (Mtime.Span.t option, string) result;
}

type ask = Pause | Resume | Seek of Mtime.Span.t | Stop

type t = {
  devices : Device.device list R.accessor;
      (** Those that answered last, which play video. *)
  set_devices : Device.device list R.setter;
  phase : phase R.accessor;
  set_phase : phase R.setter;
  asks : ask Eio.Stream.t;
  mutable pin : string Eio.Promise.u option;
  mutable cancelled : bool;  (** Its pairing, by whoever was asked the PIN. *)
  sender : sender;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  settings : Eio.Fs.dir_ty Eio.Path.t;
}

let create ~sender ~mono_clock ~settings =
  let phase, set_phase = R.create_signal Off in
  let devices, set_devices = R.create_signal [] in
  {
    devices;
    set_devices;
    phase;
    set_phase;
    asks = Eio.Stream.create 16;
    pin = None;
    cancelled = false;
    sender;
    mono_clock :> Eio.Time.Mono.ty Eio.Resource.t;
    settings :> Eio.Fs.dir_ty Eio.Path.t;
  }

let phase t = R.get t.phase

let is_on t =
  match R.get t.phase with
  | Connecting _ | Casting _ -> true
  | Off | Finding | Asking_pin _ | Lost _ -> false

let is_asking t =
  match R.get t.phase with
  | Asking_pin _ -> true
  | Off | Finding | Connecting _ | Casting _ | Lost _ -> false

(* What the device shows, while it is asked the PIN. *)
let answer_pin t pin =
  Option.iter (fun u -> ignore (Eio.Promise.try_resolve u pin : bool)) t.pin;
  t.pin <- None

(* No PIN: the pairing fails, and that is not said, as it was wanted. *)
let cancel t =
  t.cancelled <- true;
  answer_pin t ""

let ask t what = if is_on t then Eio.Stream.add t.asks what

(* The keys of a pairing are kept with the program's settings, one file a
   device, as each device knows this computer by its own. *)
let keys_file t (device : Device.device) =
  let name = String.map (function '/' | '\000' -> '-' | c -> c) device.name in
  Eio.Path.(t.settings / "Kino" / "AirPlay" / name)

(* How often the network is asked again, so that a device turned on later is
   found. *)
let again = Mtime.Span.(30 * s)

let same_device (a : Device.device) (b : Device.device) =
  String.equal a.name b.name
  && Ipaddr.V4.compare a.address b.address = 0
  && a.port = b.port

(* Keeps [devices] to those that answer. *)
let watch t =
  App.fork (fun () ->
      let rec look () =
        let found =
          List.filter
            (fun (d : Device.device) -> d.plays_video)
            (t.sender.find ())
        in
        if
          not
            (List.equal same_device found
               (R.untrack (fun () -> R.get t.devices)))
        then R.set t.set_devices found;
        Eio.Time.Mono.sleep_span t.mono_clock again;
        look ()
      in
      look ())

let devices t = R.get t.devices

let keys t device =
  let file = keys_file t device in
  let kept =
    match Eio.Path.load file with
    | exception Eio.Io _ -> None
    | text -> Airplay.Pairing.keys_of_string text
  in
  match kept with
  | Some keys -> Ok keys
  | None -> (
      let pin () =
        let asked, u = Eio.Promise.create () in
        t.pin <- Some u;
        R.set t.set_phase (Asking_pin device);
        let pin = Eio.Promise.await asked in
        R.set t.set_phase (Connecting device);
        pin
      in
      match t.sender.pair device ~pin with
      | Error _ as e -> e
      | Ok _ when t.cancelled -> Error "The pairing was cancelled."
      | Ok keys ->
          (* Not kept, they do for now, and the PIN is asked again. *)
          (match
             Option.iter
               (fun (folder, _) ->
                 Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 folder)
               (Eio.Path.split file);
             Eio.Path.save ~create:(`Or_truncate 0o600) file
               (Airplay.Pairing.keys_to_string keys)
           with
          | () -> ()
          | exception (Eio.Io _ as why) ->
              L.warn (fun m ->
                  m "a device's keys were not kept: %a" Eio.Exn.pp why));
          Ok keys)

(* How long a device may take to start playing before it is given up. *)
let patience = Mtime.Span.(30 * s)
let tick = Mtime.Span.(1 * s)

(* Follows the session until it ends, doing what is asked of it; where it
   ended, if it was playing. *)
let follow t device session =
  let waited = ref Mtime.Span.zero and last = ref None in
  let rec go () =
    match
      Eio.Fiber.first
        (fun () -> `Asked (Eio.Stream.take t.asks))
        (fun () ->
          Eio.Time.Mono.sleep_span t.mono_clock tick;
          `Tick)
    with
    | `Asked Stop -> Ok !last
    | `Asked what ->
        let done_ =
          match what with
          | Pause -> session.pause ()
          | Resume -> session.resume ()
          | Seek span -> session.seek span
          | Stop -> Ok ()
        in
        Result.bind done_ go
    | `Tick -> (
        match session.state () with
        | Error _ as e -> e
        | Ok (Failed why) -> Error why
        | Ok (Playing { position; duration; paused }) ->
            last := Some position;
            R.set t.set_phase (Casting { device; position; duration; paused });
            go ()
        | Ok Waiting -> (
            match !last with
            | Some _ -> Ok !last
            | None ->
                waited := Mtime.Span.add !waited tick;
                if Mtime.Span.compare !waited patience > 0 then
                  Error "It did not start playing."
                else go ()))
  in
  go ()

(* Plays the file at [path] on [device] from [start], then gives [ended] where
   it stopped, or [None]. *)
let start t device ~path ~start ~ended =
  if not (is_on t || is_asking t) then (
    let rec drain () =
      match Eio.Stream.take_nonblocking t.asks with
      | Some _ -> drain ()
      | None -> ()
    in
    drain ();
    t.cancelled <- false;
    R.set t.set_phase (Connecting device);
    App.fork (fun () ->
        let played =
          Result.bind (keys t device) (fun keys ->
              t.sender.play device keys ~path ~start (follow t device))
        in
        match played with
        | Ok at ->
            R.set t.set_phase Off;
            ended at
        | Error why ->
            R.set t.set_phase (if t.cancelled then Off else Lost why);
            ended None))

let forget t = R.set t.set_phase Off
