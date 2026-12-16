type device = {
  name : string;
  address : Ipaddr.V4.t;
  port : int;
  model : string option;
  plays_video : bool;
}

let service = [ "_airplay"; "_tcp"; "local" ]

(* RFC 1035, 3.2.2. *)
let type_a = 1
let type_ptr = 12
let type_txt = 16
let type_srv = 33

let query =
  let b = Buffer.create 64 in
  (* Identifier, flags, one question, no answers. *)
  List.iter (Buffer.add_uint16_be b) [ 0; 0; 1; 0; 0; 0 ];
  List.iter
    (fun label ->
      Buffer.add_uint8 b (String.length label);
      Buffer.add_string b label)
    service;
  Buffer.add_uint8 b 0;
  Buffer.add_uint16_be b type_ptr;
  Buffer.add_uint16_be b 1;
  Buffer.contents b

type record =
  | Pointer of string list * string list
  | Service of string list * int * string list
  | Text of string list * (string * string) list
  | Address of string list * Ipaddr.V4.t
  | Other

exception Malformed

(* Reads a name at [offset]: its labels and where what follows it starts.
   A pointer may not lead forward, so a name is read in finite steps. *)
let name s offset =
  let n = String.length s in
  let rec labels at ~limit acc =
    if at >= n then raise Malformed
    else
      let len = String.get_uint8 s at in
      if len = 0 then (List.rev acc, at + 1)
      else if len land 0xc0 = 0xc0 then (
        if at + 1 >= n then raise Malformed;
        let target = ((len land 0x3f) lsl 8) lor String.get_uint8 s (at + 1) in
        if target >= limit then raise Malformed;
        let rest, (_ : int) = labels target ~limit:target [] in
        (List.rev_append acc rest, at + 2))
      else if at + 1 + len > n then raise Malformed
      else labels (at + 1 + len) ~limit (String.sub s (at + 1) len :: acc)
  in
  labels offset ~limit:offset []

let txt rdata =
  let rec go at acc =
    if at >= String.length rdata then List.rev acc
    else
      let len = String.get_uint8 rdata at in
      if at + 1 + len > String.length rdata then List.rev acc
      else
        let entry = String.sub rdata (at + 1) len in
        let pair =
          match String.index_opt entry '=' with
          | Some i ->
              (String.sub entry 0 i, String.sub entry (i + 1) (len - i - 1))
          | None -> (entry, "")
        in
        go (at + 1 + len) (pair :: acc)
  in
  go 0 []

let records s =
  let n = String.length s in
  if n < 12 then raise Malformed;
  let count i = String.get_uint16_be s (4 + (2 * i)) in
  let questions = count 0 in
  let answers = count 1 + count 2 + count 3 in
  let rec skip_questions at k =
    if k = 0 then at
    else
      let (_ : string list), at = name s at in
      skip_questions (at + 4) (k - 1)
  in
  let rec read at k acc =
    if k = 0 then List.rev acc
    else
      let owner, at = name s at in
      if at + 10 > n then raise Malformed;
      let kind = String.get_uint16_be s at in
      let len = String.get_uint16_be s (at + 8) in
      let data = at + 10 in
      if data + len > n then raise Malformed;
      let record =
        if kind = type_ptr then Pointer (owner, fst (name s data))
        else if kind = type_srv && len >= 6 then
          Service
            (owner, String.get_uint16_be s (data + 4), fst (name s (data + 6)))
        else if kind = type_txt then Text (owner, txt (String.sub s data len))
        else if kind = type_a && len = 4 then
          Address (owner, Ipaddr.V4.of_octets_exn (String.sub s data 4))
        else Other
      in
      read (data + len) (k - 1) (record :: acc)
  in
  read (skip_questions 12 questions) answers []

let same_name a b = List.equal String.equal a b

(* The bits of AirPlay's features that say it plays video from a URL: the
   first, and the 49th, which is the 17th of the second word. *)
let plays_video features =
  match String.split_on_char ',' features with
  | low :: rest ->
      let low = Option.value ~default:0 (int_of_string_opt low) in
      let high =
        match rest with
        | high :: _ -> Option.value ~default:0 (int_of_string_opt high)
        | [] -> 0
      in
      low land 1 = 1 || (high lsr 17) land 1 = 1
  | [] -> false

let service_of instance = function
  | Service (o, port, target) when same_name o instance -> Some (port, target)
  | Pointer _ | Service _ | Text _ | Address _ | Other -> None

let text_of instance = function
  | Text (o, pairs) when same_name o instance -> Some pairs
  | Pointer _ | Service _ | Text _ | Address _ | Other -> None

let address_of target = function
  | Address (o, ip) when same_name o target -> Some ip
  | Pointer _ | Service _ | Text _ | Address _ | Other -> None

let device records instance =
  let text =
    Option.value ~default:[] (List.find_map (text_of instance) records)
  in
  match (List.find_map (service_of instance) records, instance) with
  | Some (port, target), label :: _ ->
      List.find_map (address_of target) records
      |> Option.map (fun address ->
          {
            name = label;
            address;
            port;
            model = List.assoc_opt "model" text;
            plays_video =
              plays_video
                (Option.value ~default:"" (List.assoc_opt "features" text));
          })
  | None, _ | Some _, [] -> None

let parse s =
  match records s with
  | exception Malformed -> []
  | records ->
      List.filter_map
        (function
          | Pointer (owner, instance) when same_name owner service ->
              device records instance
          | Pointer _ | Service _ | Text _ | Address _ | Other -> None)
        records

let mdns_group =
  Eio.Net.Ipaddr.of_raw
    (Ipaddr.V4.to_octets (Ipaddr.V4.of_string_exn "224.0.0.251"))

let mdns_port = 5353

(* The addresses of this computer's own name, other than loopback: a
   query sent from an unbound socket goes where the system routes multicast,
   which a VPN may have taken, so it is sent from each of these as well. *)
let local_addresses net =
  match Eio.Net.getaddrinfo net (Unix.gethostname ()) with
  | exception Eio.Io _ -> []
  | addresses ->
      List.filter_map
        (function
          | `Udp (ip, _) | `Tcp (ip, _) -> (
              match
                Ipaddr.V4.of_string (Fmt.to_to_string Eio.Net.Ipaddr.pp ip)
              with
              | Ok a when not (Ipaddr.V4.Prefix.mem a Ipaddr.V4.Prefix.loopback)
                ->
                  Some a
              | Ok _ | Error _ -> None)
          | `Unix _ -> None)
        addresses
      |> List.sort_uniq Ipaddr.V4.compare

let find ~net ~mono_clock ?(wait = Mtime.Span.(2 * s)) () =
  Eio.Switch.run @@ fun sw ->
  let sockets =
    List.map
      (fun ip -> Eio.Net.datagram_socket ~sw net (`Udp (ip, 0)))
      (Eio.Net.Ipaddr.V4.any
      :: List.map
           (fun a -> Eio.Net.Ipaddr.of_raw (Ipaddr.V4.to_octets a))
           (local_addresses net))
  in
  let found = ref [] in
  let send () =
    List.iter
      (fun socket ->
        try
          Eio.Net.send socket
            ~dst:(`Udp (mdns_group, mdns_port))
            [ Cstruct.of_string query ]
        with Eio.Io _ -> ())
      sockets
  in
  let receive socket () =
    let buffer = Cstruct.create 9000 in
    while true do
      let (_ : Eio.Net.Sockaddr.datagram), n = Eio.Net.recv socket buffer in
      List.iter
        (fun d ->
          if
            not
              (List.exists
                 (fun (e : device) -> String.equal e.name d.name)
                 !found)
          then found := !found @ [ d ])
        (parse (Cstruct.to_string ~len:n buffer))
    done
  in
  (* Asked twice, as a packet sent once over Wi-Fi is sometimes lost. *)
  let ask () =
    send ();
    Eio.Time.Mono.sleep_span mono_clock Mtime.Span.(500 * ms);
    send ();
    Eio.Time.Mono.sleep_span mono_clock wait
  in
  Eio.Fiber.first ask (fun () -> Eio.Fiber.all (List.map receive sockets));
  !found
