module Buf_read = Eio.Buf_read

type message = {
  start : string;
  headers : (string * string) list;
  body : string;
}

type error =
  [ `Connection_closed
  | `Connection_malformed of string
  | `Connection_tampered
  | `Connection_timeout
  | `Connection_refused of int * string ]

let error_to_string : [< error ] -> string = function
  | `Connection_closed -> "the device closed the connection"
  | `Connection_malformed why -> "the device's answer is malformed: " ^ why
  | `Connection_tampered -> "an encrypted frame failed its check"
  | `Connection_timeout -> "the device did not answer in time"
  | `Connection_refused (status, reason) ->
      Printf.sprintf "the device refused: %d %s" status reason

type t = {
  flow : Eio.Flow.two_way_ty Eio.Resource.t;
  input : Buf_read.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  lock : Eio.Mutex.t;
  mutable channel : Hap.Channel.t option;
  mutable pending : string;  (** Read and not yet part of a message. *)
  mutable broken : bool;
}

(* A message's head is small; this bounds what a broken peer makes us hold. *)
let largest_read = 16 * 1024 * 1024

let create ~mono_clock flow =
  let flow = (flow :> Eio.Flow.two_way_ty Eio.Resource.t) in
  {
    flow;
    input = Buf_read.of_flow flow ~max_size:largest_read;
    mono_clock :> Eio.Time.Mono.ty Eio.Resource.t;
    lock = Eio.Mutex.create ();
    channel = None;
    pending = "";
    broken = false;
  }

let encrypt t ~write_key ~read_key =
  t.channel <- Some (Hap.Channel.create ~write_key ~read_key)

let ( let* ) = Result.bind

let write t data =
  let data =
    match t.channel with
    | None -> data
    | Some channel -> Hap.Channel.write channel data
  in
  match Eio.Flow.copy_string data t.flow with
  | () -> Ok ()
  | exception (Eio.Io _ | End_of_file) -> Error `Connection_closed

(* Adds to [pending] what arrives next: whatever has come, or one frame. *)
let read_more t =
  let read () =
    match t.channel with
    | None ->
        Buf_read.ensure t.input 1;
        let s = Cstruct.to_string (Buf_read.peek t.input) in
        Buf_read.consume t.input (String.length s);
        Ok s
    | Some channel -> (
        let header = Buf_read.take Hap.Channel.header_size t.input in
        let payload = Buf_read.take (Hap.Channel.payload_size header) t.input in
        match Hap.Channel.read channel ~header payload with
        | Some s -> Ok s
        | None -> Error `Connection_tampered)
  in
  match read () with
  | Ok s ->
      t.pending <- t.pending ^ s;
      Ok ()
  | Error _ as e -> e
  | exception (Eio.Io _ | End_of_file | Buf_read.Buffer_limit_exceeded) ->
      Error `Connection_closed

let find_blank_line s =
  let rec go i =
    if i + 4 > String.length s then None
    else if String.equal (String.sub s i 4) "\r\n\r\n" then Some i
    else go (i + 1)
  in
  go 0

let parse_headers lines =
  List.filter_map
    (fun line ->
      match String.index_opt line ':' with
      | None -> None
      | Some i ->
          Some
            ( String.sub line 0 i,
              String.trim (String.sub line (i + 1) (String.length line - i - 1))
            ))
    lines

let header name (m : message) =
  List.find_map
    (fun (k, v) ->
      if String.equal (String.lowercase_ascii k) (String.lowercase_ascii name)
      then Some v
      else None)
    m.headers

let rec read_message t =
  match find_blank_line t.pending with
  | None ->
      let* () = read_more t in
      read_message t
  | Some blank -> (
      let head = String.sub t.pending 0 blank in
      match String.split_on_char '\n' head |> List.map String.trim with
      | [] -> Error (`Connection_malformed "empty message")
      | start :: lines -> (
          let headers = parse_headers lines in
          let length =
            match header "Content-Length" { start; headers; body = "" } with
            | None -> Some 0
            | Some n -> int_of_string_opt n
          in
          match length with
          | None -> Error (`Connection_malformed "Content-Length")
          | Some length when length < 0 || length > largest_read ->
              Error (`Connection_malformed "Content-Length")
          | Some length ->
              let total = blank + 4 + length in
              let rec whole () =
                if String.length t.pending >= total then Ok ()
                else
                  let* () = read_more t in
                  whole ()
              in
              let* () = whole () in
              let body = String.sub t.pending (blank + 4) length in
              t.pending <-
                String.sub t.pending total (String.length t.pending - total);
              Ok { start; headers; body }))

let status (m : message) =
  match String.split_on_char ' ' m.start with
  | _protocol :: code :: _ -> int_of_string_opt code
  | _ -> None

let reason (m : message) =
  match String.split_on_char ' ' m.start with
  | _protocol :: _code :: words -> String.concat " " words
  | _ -> ""

let format ~start ~headers ~body =
  let b = Buffer.create (256 + String.length body) in
  Buffer.add_string b start;
  Buffer.add_string b "\r\n";
  List.iter
    (fun (k, v) ->
      Buffer.add_string b k;
      Buffer.add_string b ": ";
      Buffer.add_string b v;
      Buffer.add_string b "\r\n")
    headers;
  Buffer.add_string b "\r\n";
  Buffer.add_string b body;
  Buffer.contents b

let default_timeout = Mtime.Span.(10 * s)

let request t ?(protocol = "HTTP/1.1") ?(headers = []) ?(body = "")
    ?(timeout = default_timeout) meth target =
  Eio.Mutex.use_rw ~protect:false t.lock @@ fun () ->
  if t.broken then Error `Connection_closed
  else
    let headers =
      if String.length body > 0 then
        headers @ [ ("Content-Length", string_of_int (String.length body)) ]
      else headers
    in
    let exchange () =
      let* () =
        write t
          (format
             ~start:(String.concat " " [ meth; target; protocol ])
             ~headers ~body)
      in
      read_message t
    in
    match
      Eio.Time.Timeout.run (Eio.Time.Timeout.v t.mono_clock timeout) exchange
    with
    | Error `Timeout ->
        t.broken <- true;
        Error `Connection_timeout
    | Error (#error as e) ->
        t.broken <- true;
        Error e
    | Ok answer -> (
        match status answer with
        | Some code when code >= 200 && code < 300 -> Ok answer
        | Some code -> Error (`Connection_refused (code, reason answer))
        | None -> Error (`Connection_malformed "status line"))

let next_request t = read_message t

let answer t (request : message) headers =
  let protocol =
    match List.rev (String.split_on_char ' ' request.start) with
    | protocol :: _ -> protocol
    | [] -> "RTSP/1.0"
  in
  let echoed =
    List.filter_map
      (fun name -> Option.map (fun v -> (name, v)) (header name request))
      [ "CSeq"; "Server" ]
  in
  write t
    (format ~start:(protocol ^ " 200 OK")
       ~headers:(echoed @ headers @ [ ("Content-Length", "0") ])
       ~body:"")
