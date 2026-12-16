type error =
  [ Pairing.error
  | `Session_malformed of string
  | `Session_unreachable of string ]

let error_to_string : [< error ] -> string = function
  | #Pairing.error as e -> Pairing.error_to_string e
  | `Session_malformed why -> "the device's answer is malformed: " ^ why
  | `Session_unreachable why -> "the device cannot be reached: " ^ why

let ( let* ) = Result.bind
let eio_address ip = Eio.Net.Ipaddr.of_raw (Ipaddr.V4.to_octets ip)

let connect ~sw ~net ~mono_clock (device : Discovery.device) port =
  match Eio.Net.connect ~sw net (`Tcp (eio_address device.address, port)) with
  | socket -> Ok (socket, Connection.create ~mono_clock socket)
  | exception Eio.Io (e, _) ->
      Error (`Session_unreachable (Fmt.str "%a" Eio.Exn.pp_err e))

let pair ~net ~mono_clock (device : Discovery.device) ~pin =
  Eio.Switch.run @@ fun sw ->
  let* (_ : _ Eio.Net.stream_socket), connection =
    connect ~sw ~net ~mono_clock device device.port
  in
  let* requested = Pairing.request_pin connection in
  Pairing.finish connection requested ~pin:(pin ())

type t = {
  control : Connection.t;
  sequence : int Atomic.t;
  remote_id : string;
  active_remote : string;
  target : string;  (** The session's RTSP address. *)
}

type state =
  | Waiting
  | Playing of {
      position : Mtime.Span.t;
      duration : Mtime.Span.t;
      paused : bool;
    }
  | Failed of string

let random_hex n =
  let r = Mirage_crypto_rng.generate n in
  String.concat ""
    (List.init n (fun i -> Printf.sprintf "%02X" (Char.code r.[i])))

let uuid () =
  let r = random_hex 16 in
  String.concat "-"
    [
      String.sub r 0 8;
      String.sub r 8 4;
      String.sub r 12 4;
      String.sub r 16 4;
      String.sub r 20 12;
    ]

let binary_plist = "application/x-apple-binary-plist"

(* What AirPlay 2's senders send, after pyatv, which Apple TVs answer. *)
let user_agent = "AirPlay/550.10"

let rtsp t ?body meth target =
  let headers =
    [
      ("User-Agent", user_agent);
      ("CSeq", string_of_int (Atomic.fetch_and_add t.sequence 1));
      ("DACP-ID", t.remote_id);
      ("Active-Remote", t.active_remote);
      ("Client-Instance", t.remote_id);
    ]
  in
  match body with
  | None ->
      Connection.request t.control ~protocol:"RTSP/1.0" ~headers meth target
  | Some plist ->
      Connection.request t.control ~protocol:"RTSP/1.0"
        ~headers:(headers @ [ ("Content-Type", binary_plist) ])
        ~body:(Plist.encode plist) meth target

let local_address socket =
  match Eio_unix.Resource.fd_opt socket with
  | None -> Error (`Session_unreachable "no local address")
  | Some fd -> (
      match Eio_unix.Fd.use_exn "getsockname" fd Unix.getsockname with
      | Unix.ADDR_INET (a, port) -> (
          match Ipaddr.V4.of_string (Unix.string_of_inet_addr a) with
          | Ok ip -> Ok (ip, port)
          | Error _ -> Error (`Session_unreachable "not IPv4"))
      | Unix.ADDR_UNIX _ -> Error (`Session_unreachable "not IPv4"))

(* NTP's time: seconds since 1900, then the fraction in 32 bits. *)
let ntp_now now =
  let seconds_1900_to_1970 = 0x83aa7e80 in
  let days, ps = Ptime.Span.to_d_ps (Ptime.to_span (now ())) in
  let seconds =
    (days * 86_400) + Int64.to_int (Int64.div ps 1_000_000_000_000L)
  in
  let us = Int64.to_int (Int64.rem ps 1_000_000_000_000L) / 1_000_000 in
  let b = Bytes.create 8 in
  Bytes.set_int32_be b 0 (Int32.of_int (seconds + seconds_1900_to_1970));
  Bytes.set_int32_be b 4 (Int32.of_int ((us lsl 32) / 1_000_000));
  Bytes.to_string b

(* The device asks the time as AirPlay's timing protocol does, an RTP
   header and three NTP times: this answers that it was received and sent
   now, echoing when it was asked. *)
let answer_timing ~now request =
  if String.length request < 32 then None
  else
    let b = Bytes.make 32 '\000' in
    Bytes.set b 0 request.[0];
    Bytes.set_uint8 b 1 0xd3;
    Bytes.set_uint16_be b 2 7;
    Bytes.blit_string request 24 b 8 8;
    let t = ntp_now now in
    Bytes.blit_string t 0 b 16 8;
    Bytes.blit_string t 0 b 24 8;
    Some (Bytes.to_string b)

let serve_timing ~sw ~net ~now ip =
  let socket = Eio.Net.datagram_socket ~sw net (`Udp (eio_address ip, 0)) in
  let* (_ : Ipaddr.V4.t), port = local_address socket in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let buffer = Cstruct.create 128 in
      while true do
        let from, n = Eio.Net.recv socket buffer in
        match answer_timing ~now (Cstruct.to_string ~len:n buffer) with
        | Some reply ->
            Eio.Net.send socket ~dst:from [ Cstruct.of_string reply ]
        | None -> ()
      done;
      `Stop_daemon);
  Ok port

(* The device opens requests of its own on the event channel; each is
   answered with an empty 200, as nothing here needs them. *)
let serve_events ~sw ~net ~mono_clock device verified port =
  let rec attempt left =
    match connect ~sw ~net ~mono_clock device port with
    | Ok c -> Ok c
    | Error _ when left > 0 ->
        Eio.Time.Mono.sleep_span mono_clock Mtime.Span.(500 * ms);
        attempt (left - 1)
    | Error e -> Error e
  in
  let* (_ : _ Eio.Net.stream_socket), events = attempt 5 in
  let keys =
    Pairing.channel_keys verified ~salt:"Events-Salt"
      ~write:"Events-Read-Encryption-Key" ~read:"Events-Write-Encryption-Key"
  in
  Connection.encrypt events ~write_key:keys.write_key ~read_key:keys.read_key;
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        match Connection.next_request events with
        | Error _ -> `Stop_daemon
        | Ok request -> (
            match
              Connection.answer events request [ ("Audio-Latency", "0") ]
            with
            | Ok () -> loop ()
            | Error _ -> `Stop_daemon)
      in
      loop ());
  Ok ()

let feedback_interval = Mtime.Span.(2 * s)

let play ~net ~mono_clock ~now (device : Discovery.device) keys ~url
    ?(start = Mtime.Span.zero) f =
  Eio.Switch.run @@ fun sw ->
  let* socket, control = connect ~sw ~net ~mono_clock device device.port in
  let* local, (_ : int) = local_address socket in
  let* verified = Pairing.verify control keys in
  let t =
    {
      control;
      sequence = Atomic.make 0;
      remote_id = random_hex 8;
      active_remote =
        (let r = Mirage_crypto_rng.generate 4 in
         string_of_int
           ((String.get_uint16_be r 0 lsl 16) lor String.get_uint16_be r 2));
      target =
        Printf.sprintf "rtsp://%s/%d"
          (Ipaddr.V4.to_string local)
          (String.get_uint16_be (Mirage_crypto_rng.generate 2) 0);
    }
  in
  let* timing_port = serve_timing ~sw ~net ~now local in
  let* answer =
    rtsp t "SETUP" t.target
      ~body:
        (Plist.Dict
           [
             ("deviceID", String "AA:BB:CC:DD:EE:FF");
             ("sessionUUID", String (uuid ()));
             ("timingPort", Int timing_port);
             ("timingProtocol", String "NTP");
             ("isMultiSelectAirPlay", Bool true);
             ("groupContainsGroupLeader", Bool false);
             ("macAddress", String "AA:BB:CC:DD:EE:FF");
             ("model", String "iPhone14,3");
             ("name", String "Kino");
             ("osBuildVersion", String "20F66");
             ("osName", String "iPhone OS");
             ("osVersion", String "16.5");
             ("senderSupportsRelay", Bool false);
             ("sourceVersion", String "690.7.1");
             ("statsCollectionEnabled", Bool false);
           ])
  in
  let* setup = Plist.decode answer.body in
  let* event_port =
    match Plist.member "eventPort" setup with
    | Some (Int port) -> Ok port
    | _ -> Error (`Session_malformed "no eventPort")
  in
  let* () = serve_events ~sw ~net ~mono_clock device verified event_port in
  let* (_ : Connection.message) = rtsp t "RECORD" t.target in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      while true do
        (* A missed heartbeat is not a failure: the next one may arrive. *)
        (match rtsp t "POST" "/feedback" with Ok _ | Error _ -> ());
        Eio.Time.Mono.sleep_span mono_clock feedback_interval
      done;
      `Stop_daemon);
  let seconds span = Mtime.Span.to_float_ns span /. 1e9 in
  let body =
    Plist.encode
      (Plist.Dict
         [
           ("Content-Location", String (url local));
           ("Start-Position-Seconds", Real (seconds start));
           ("uuid", String (uuid ()));
           ("streamType", Int 1);
           ("mediaType", String "file");
           ("mightSupportStorePastisKeyRequests", Bool true);
           ("playbackRestrictions", Int 0);
           ("volume", Real 1.0);
           ("referenceRestrictions", Int 3);
           ("clientBundleID", String "io.getsente.Kino");
           ("clientProcName", String "Kino");
           ("rate", Real 1.0);
         ])
  in
  let session_id = String.lowercase_ascii (uuid ()) in
  let rec request_play retries =
    match
      Connection.request control ~body
        ~headers:
          [
            ("User-Agent", user_agent);
            ("Content-Type", binary_plist);
            ("X-Apple-ProtocolVersion", "1");
            ("X-Apple-Session-ID", session_id);
            ("X-Apple-Stream-ID", "1");
          ]
        "POST" "/play"
    with
    (* An Apple TV sometimes answers 500 to a first try. *)
    | Error (`Connection_refused (500, _)) when retries > 0 ->
        Eio.Time.Mono.sleep_span mono_clock Mtime.Span.(1 * s);
        request_play (retries - 1)
    | result -> result
  in
  let* (_ : Connection.message) = request_play 2 in
  let property name value =
    rtsp t "PUT" ("/setProperty?" ^ name)
      ~body:(Plist.Dict [ ("value", value) ])
  in
  let no_end =
    Plist.Dict
      [
        ("flags", Int 0);
        ("value", Int 0);
        ("epoch", Int 0);
        ("timescale", Int 0);
      ]
  in
  let* (_ : Connection.message) =
    property "isInterestedInDateRange" (Bool true)
  in
  let* (_ : Connection.message) = property "actionAtItemEnd" (Int 0) in
  let* (_ : Connection.message) = rtsp t "POST" "/rate?value=1.000000" in
  let* (_ : Connection.message) = property "forwardEndTime" no_end in
  let* (_ : Connection.message) = property "reverseEndTime" no_end in
  Ok (f t)

let span_of_seconds = function
  | Some x when Float.is_finite x && x >= 0. -> Mtime.Span.of_float_ns (x *. 1e9)
  | _ -> None

let state t =
  let* answer =
    Connection.request t.control
      ~headers:[ ("User-Agent", user_agent) ]
      "GET" "/playback-info"
  in
  if String.length answer.body = 0 then Ok Waiting
  else
    let* info = Plist.decode answer.body in
    match Plist.member "error" info with
    | Some error ->
        let code =
          Option.bind (Plist.member "code" error) Plist.number
          |> Option.fold ~none:"unknown" ~some:(Printf.sprintf "%.0f")
        in
        let domain =
          match Plist.member "domain" error with
          | Some (String d) -> d
          | _ -> "unknown"
        in
        Ok (Failed (Printf.sprintf "error %s in %s" code domain))
    | None -> (
        let number key = Option.bind (Plist.member key info) Plist.number in
        match
          ( span_of_seconds (number "duration"),
            span_of_seconds (number "position") )
        with
        | Some duration, Some position ->
            let paused =
              match number "rate" with
              | Some r -> Float.equal r 0.
              | None -> false
            in
            Ok (Playing { position; duration; paused })
        | Some duration, None ->
            Ok
              (Playing { position = Mtime.Span.zero; duration; paused = false })
        | None, _ -> Ok Waiting)

let rate t value =
  let* (_ : Connection.message) =
    rtsp t "POST" (Printf.sprintf "/rate?value=%f" value)
  in
  Ok ()

let pause t = rate t 0.
let resume t = rate t 1.

let seek t position =
  let* (_ : Connection.message) =
    rtsp t "POST"
      (Printf.sprintf "/scrub?position=%f"
         (Mtime.Span.to_float_ns position /. 1e9))
  in
  Ok ()
