module A = Airplay

let unhex h =
  String.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let hex s =
  String.concat ""
    (List.init (String.length s) (fun i ->
         Printf.sprintf "%02x" (Char.code s.[i])))

let bytes_from first n = String.init n (fun i -> Char.chr (first + i))

let srp_answers_as_srptools () =
  let client = A.Srp.client ~secret:(bytes_from 32 32) in
  Alcotest.(check string) "A" Vectors.srp_a (hex (A.Srp.public client));
  match
    A.Srp.answer client ~user:"Pair-Setup" ~password:"1234"
      ~salt:(bytes_from 1 16) ~server_public:(unhex Vectors.srp_b)
  with
  | Error `Srp_bad_server_public -> Alcotest.fail "refused an honest B"
  | Ok a ->
      Alcotest.(check string) "K" Vectors.srp_k (hex a.session_key);
      Alcotest.(check string) "M1" Vectors.srp_m1 (hex a.proof);
      Alcotest.(check string) "M2" Vectors.srp_m2 (hex a.server_proof)

let srp_refuses_zero () =
  let client = A.Srp.client ~secret:(bytes_from 32 32) in
  match
    A.Srp.answer client ~user:"Pair-Setup" ~password:"1234"
      ~salt:(bytes_from 1 16) ~server_public:"\000"
  with
  | Error `Srp_bad_server_public -> ()
  | Ok _ -> Alcotest.fail "took B = 0"

let hkdf () =
  Alcotest.(check string)
    "key" Vectors.hkdf_control
    (hex
       (A.Hap.derive ~salt:"Control-Salt" ~info:"Control-Write-Encryption-Key"
          "secret"))

let key c = String.make 32 c

let seal_round_trip () =
  let sealed = A.Hap.seal ~key:(key 'k') ~label:"PS-Msg05" "hello" in
  Alcotest.(check (option string))
    "opened" (Some "hello")
    (A.Hap.unseal ~key:(key 'k') ~label:"PS-Msg05" sealed);
  Alcotest.(check (option string))
    "another label" None
    (A.Hap.unseal ~key:(key 'k') ~label:"PS-Msg06" sealed);
  Alcotest.(check (option string))
    "too short" None
    (A.Hap.unseal ~key:(key 'k') ~label:"PS-Msg05" "short")

(* Reads frames as the other end does, its keys the other way round. *)
let read_frames channel wire =
  let rec go offset acc =
    if offset >= String.length wire then Some (String.concat "" (List.rev acc))
    else
      let header = String.sub wire offset A.Hap.Channel.header_size in
      let n = A.Hap.Channel.payload_size header in
      let payload = String.sub wire (offset + A.Hap.Channel.header_size) n in
      match A.Hap.Channel.read channel ~header payload with
      | None -> None
      | Some s -> go (offset + A.Hap.Channel.header_size + n) (s :: acc)
  in
  go 0 []

let channel_round_trip () =
  let ours = A.Hap.Channel.create ~write_key:(key 'w') ~read_key:(key 'r') in
  let theirs = A.Hap.Channel.create ~write_key:(key 'r') ~read_key:(key 'w') in
  let long = String.init 3000 (fun i -> Char.chr (i mod 256)) in
  let wire = A.Hap.Channel.write ours long in
  Alcotest.(check int)
    "three frames"
    (3000 + (3 * (2 + 16)))
    (String.length wire);
  Alcotest.(check (option string)) "read" (Some long) (read_frames theirs wire);
  let next = A.Hap.Channel.write ours "next" in
  Alcotest.(check (option string))
    "counter moves on" (Some "next") (read_frames theirs next)

let channel_refuses_replay () =
  let ours = A.Hap.Channel.create ~write_key:(key 'w') ~read_key:(key 'r') in
  let theirs = A.Hap.Channel.create ~write_key:(key 'r') ~read_key:(key 'w') in
  let wire = A.Hap.Channel.write ours "once" in
  Alcotest.(check (option string))
    "first" (Some "once") (read_frames theirs wire);
  Alcotest.(check (option string)) "again" None (read_frames theirs wire)

let tlv8_splits_long_values () =
  let salt = String.make 600 's' in
  let encoded = A.Tlv8.encode [ (A.Tlv8.State, "\002"); (A.Tlv8.Salt, salt) ] in
  Alcotest.(check int)
    "three items for 600 bytes"
    (3 + 2 + 255 + 2 + 255 + 2 + 90)
    (String.length encoded);
  match A.Tlv8.decode encoded with
  | Error `Tlv8_truncated -> Alcotest.fail "truncated"
  | Ok items ->
      Alcotest.(check (option string))
        "salt" (Some salt)
        (A.Tlv8.find A.Tlv8.Salt items);
      Alcotest.(check (option string))
        "state" (Some "\002")
        (A.Tlv8.find A.Tlv8.State items)

let tlv8_truncated () =
  match A.Tlv8.decode "\006\005ab" with
  | Error `Tlv8_truncated -> ()
  | Ok _ -> Alcotest.fail "read past the end"

let tags =
  [|
    A.Tlv8.Method;
    Identifier;
    Salt;
    Public_key;
    Proof;
    Encrypted_data;
    State;
    Error;
    Signature;
    Flags;
    Other 0x42;
  |]

let tlv8_round_trip =
  QCheck.Test.make ~name:"tlv8 round trip" ~count:300
    QCheck.(
      list_size
        Gen.(0 -- 6)
        (pair (int_bound (Array.length tags - 1)) (string_size Gen.(0 -- 700))))
    (fun items ->
      (* Two items of one tag in a row, the first of 255 bytes, are one value
         by the format's own rule; give each item its own tag. *)
      let items =
        List.mapi (fun i (_, v) -> (tags.(i mod Array.length tags), v)) items
      in
      match A.Tlv8.decode (A.Tlv8.encode items) with
      | Ok decoded ->
          List.length decoded = List.length items
          && List.for_all2 (fun (_, a) (_, b) -> String.equal a b) items decoded
      | Error `Tlv8_truncated -> false)

let rec same a b =
  match (a, b) with
  | A.Plist.Bool x, A.Plist.Bool y -> Bool.equal x y
  | Int x, Int y -> Int.equal x y
  | Real x, Real y ->
      Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
  | Date x, Date y -> Ptime.equal x y
  | String x, String y | Data x, Data y -> String.equal x y
  | Array xs, Array ys ->
      List.length xs = List.length ys && List.for_all2 same xs ys
  | Dict xs, Dict ys ->
      List.length xs = List.length ys
      && List.for_all2 (fun (k, x) (l, y) -> String.equal k l && same x y) xs ys
  | (Bool _ | Int _ | Real _ | Date _ | String _ | Data _ | Array _ | Dict _), _
    ->
      false

let plist_t =
  Alcotest.testable
    (fun f v -> Format.pp_print_string f (A.Plist.encode v |> hex))
    same

let plist_from_plistlib () =
  let expected =
    A.Plist.Dict
      [
        ("Content-Location", String "http://192.168.1.2:7001/film.mp4");
        ("Start-Position-Seconds", Real 0.0);
        ("list", Array [ Int 1; Int 300; Int 70000; Int (-1) ]);
        ("mightSupportStorePastisKeyRequests", Bool true);
        ("name", String "Café");
        ("rate", Real 1.0);
        ("streamType", Int 1);
      ]
  in
  match A.Plist.decode (unhex Vectors.plist_setup) with
  | Error e -> Alcotest.fail (A.Plist.error_to_string e)
  | Ok v -> Alcotest.check plist_t "decoded" expected v

let plist_refuses_cycles () =
  (* An array, object 0, that holds itself. *)
  let s =
    "bplist00" ^ "\xa1\x00" ^ "\x08" ^ String.make 6 '\000' ^ "\001\001"
    ^ "\000\000\000\000\000\000\000\001" ^ "\000\000\000\000\000\000\000\000"
    ^ "\000\000\000\000\000\000\000\010"
  in
  match A.Plist.decode s with
  | Error (`Plist_malformed _) -> ()
  | Ok _ -> Alcotest.fail "decoded an object that holds itself"

let plist_refuses_truncated () =
  let s = unhex Vectors.plist_setup in
  match A.Plist.decode (String.sub s 0 (String.length s - 1)) with
  | Error (`Plist_malformed _) -> ()
  | Ok _ -> Alcotest.fail "decoded a truncated list"

let plist_gen =
  QCheck.Gen.(
    sized
    @@ fix (fun self n ->
        let leaf =
          oneof
            [
              map (fun b -> A.Plist.Bool b) bool;
              map (fun i -> A.Plist.Int i) int;
              map (fun x -> A.Plist.Real x) float;
              map
                (fun s -> A.Plist.String s)
                (string_size ~gen:printable (0 -- 40));
              map
                (fun s -> A.Plist.String ("é" ^ s))
                (string_size ~gen:printable (0 -- 20));
              map (fun s -> A.Plist.Data s) (string_size (0 -- 300));
            ]
        in
        if n <= 0 then leaf
        else
          oneof_weighted
            [
              (3, leaf);
              ( 1,
                map
                  (fun l -> A.Plist.Array l)
                  (list_size (0 -- 20) (self (n / 4))) );
              ( 1,
                map
                  (fun l -> A.Plist.Dict l)
                  (list_size (0 -- 20)
                     (pair
                        (string_size ~gen:printable (0 -- 10))
                        (self (n / 4)))) );
            ]))

let plist_round_trip =
  QCheck.Test.make ~name:"plist round trip" ~count:300 (QCheck.make plist_gen)
    (fun v ->
      match A.Plist.decode (A.Plist.encode v) with
      | Ok w -> same v w
      | Error _ -> false)

let () =
  Alcotest.run "airplay"
    [
      ( "srp",
        [
          Alcotest.test_case "answers as srptools" `Quick
            srp_answers_as_srptools;
          Alcotest.test_case "refuses B = 0" `Quick srp_refuses_zero;
        ] );
      ( "hap",
        [
          Alcotest.test_case "hkdf" `Quick hkdf;
          Alcotest.test_case "seal" `Quick seal_round_trip;
          Alcotest.test_case "channel" `Quick channel_round_trip;
          Alcotest.test_case "channel refuses a replay" `Quick
            channel_refuses_replay;
        ] );
      ( "tlv8",
        [
          Alcotest.test_case "splits long values" `Quick tlv8_splits_long_values;
          Alcotest.test_case "truncated" `Quick tlv8_truncated;
          QCheck_alcotest.to_alcotest tlv8_round_trip;
        ] );
      ( "plist",
        [
          Alcotest.test_case "reads plistlib's" `Quick plist_from_plistlib;
          Alcotest.test_case "refuses cycles" `Quick plist_refuses_cycles;
          Alcotest.test_case "refuses truncated" `Quick plist_refuses_truncated;
          QCheck_alcotest.to_alcotest plist_round_trip;
        ] );
    ]
