(* Playing the film on an AirPlay device: the device fetches it from this
   computer and decodes it itself, and the window becomes its remote. *)

module R = Guitype.Reactive
module App = Guitype.App
module Device = Airplay.Discovery
module Session = Airplay.Session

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

type t = {
  devices : Device.device list R.accessor;
      (** Those that answered last, which play video. *)
  set_devices : Device.device list R.setter;
  phase : phase R.accessor;
  set_phase : phase R.setter;
  asks : ask Eio.Stream.t;
  mutable pin : string Eio.Promise.u option;
  mutable cancelled : bool;  (** Its pairing, by whoever was asked the PIN. *)
  net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  fs : Eio.Fs.dir_ty Eio.Path.t;
}

let create ~net ~mono_clock ~fs =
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
    net :> [ `Generic ] Eio.Net.ty Eio.Resource.t;
    mono_clock :> Eio.Time.Mono.ty Eio.Resource.t;
    fs :> Eio.Fs.dir_ty Eio.Path.t;
  }

let phase t = R.get t.phase

let is_on t =
  match R.get t.phase with
  | Connecting _ | Casting _ -> true
  | Off | Finding | Asking_pin _ | Lost _ -> false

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
  Eio.Path.(
    t.fs / Sys.getenv "HOME" / "config" / "settings" / "Kino" / "AirPlay" / name)

let find t = Device.find ~net:t.net ~mono_clock:t.mono_clock ()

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
          List.filter (fun (d : Device.device) -> d.plays_video) (find t)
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
      match Session.pair ~net:t.net ~mono_clock:t.mono_clock device ~pin with
      | Error e -> Error (Session.error_to_string e)
      | Ok keys ->
          (match Eio.Path.split file with
          | Some (folder, _) ->
              Eio.Path.mkdirs ~exists_ok:true ~perm:0o700 folder
          | None -> ());
          Eio.Path.save ~create:(`Or_truncate 0o600) file
            (Airplay.Pairing.keys_to_string keys);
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
          | Pause -> Session.pause session
          | Resume -> Session.resume session
          | Seek span -> Session.seek session span
          | Stop -> Ok ()
        in
        Result.fold ~ok:go
          ~error:(fun e -> Error (Session.error_to_string e))
          done_
    | `Tick -> (
        match Session.state session with
        | Error e -> Error (Session.error_to_string e)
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
  if not (is_on t) then (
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
              Eio.Switch.run @@ fun sw ->
              match Share.start ~sw ~net:t.net Eio.Path.(t.fs / path) with
              | Error (`Share_unreadable why) -> Error why
              | Ok url -> (
                  match
                    Session.play ~net:t.net ~mono_clock:t.mono_clock
                      ~now:Ptime_clock.now device keys ~url ~start
                      (fun session -> follow t device session)
                  with
                  | Ok said -> said
                  | Error e -> Error (Session.error_to_string e)))
        in
        match played with
        | Ok at ->
            R.set t.set_phase Off;
            ended at
        | Error why ->
            R.set t.set_phase (if t.cancelled then Off else Lost why);
            ended None))

let forget t = R.set t.set_phase Off
