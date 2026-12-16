module Ed25519 = Mirage_crypto_ec.Ed25519
module X25519 = Mirage_crypto_ec.X25519

type keys = {
  id : string;
  secret : Ed25519.priv;
  device_id : string;
  device_key : Ed25519.pub;
}

let device_id k = k.device_id

let hex s =
  String.concat ""
    (List.init (String.length s) (fun i ->
         Printf.sprintf "%02x" (Char.code s.[i])))

let of_hex s =
  let n = String.length s in
  if n mod 2 <> 0 then None
  else
    let digit c =
      match c with
      | '0' .. '9' -> Some (Char.code c - Char.code '0')
      | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
      | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
      | _ -> None
    in
    let b = Bytes.create (n / 2) in
    let rec go i =
      if i = n / 2 then Some (Bytes.to_string b)
      else
        match (digit s.[2 * i], digit s.[(2 * i) + 1]) with
        | Some hi, Some lo ->
            Bytes.set_uint8 b i ((hi lsl 4) lor lo);
            go (i + 1)
        | _ -> None
    in
    go 0

let keys_to_string k =
  String.concat "\n"
    [
      "id " ^ hex k.id;
      "secret " ^ hex (Ed25519.priv_to_octets k.secret);
      "device-id " ^ hex k.device_id;
      "device-key " ^ hex (Ed25519.pub_to_octets k.device_key);
    ]
  ^ "\n"

let keys_of_string s =
  let fields =
    String.split_on_char '\n' s
    |> List.filter_map (fun line ->
        match String.index_opt line ' ' with
        | None -> None
        | Some i ->
            Some
              ( String.sub line 0 i,
                String.sub line (i + 1) (String.length line - i - 1) ))
  in
  let field name = Option.bind (List.assoc_opt name fields) of_hex in
  match (field "id", field "secret", field "device-id", field "device-key") with
  | Some id, Some secret, Some device_id, Some device_key -> (
      match
        (Ed25519.priv_of_octets secret, Ed25519.pub_of_octets device_key)
      with
      | Ok secret, Ok device_key -> Some { id; secret; device_id; device_key }
      | _ -> None)
  | _ -> None

type error =
  [ Connection.error
  | Plist.error
  | `Pairing_refused of string
  | `Pairing_forged
  | `Pairing_malformed of string ]

let error_to_string : [< error ] -> string = function
  | #Connection.error as e -> Connection.error_to_string e
  | #Plist.error as e -> Plist.error_to_string e
  | `Pairing_refused why -> "the device refused to pair: " ^ why
  | `Pairing_forged -> "the device's answer failed its check"
  | `Pairing_malformed why -> "the device's pairing answer is malformed: " ^ why

let ( let* ) = Result.bind

(* What pyatv sends, which Apple's devices are known to answer. *)
let headers =
  [
    ("User-Agent", "AirPlay/320.20");
    ("Connection", "keep-alive");
    ("X-Apple-HKP", "3");
    ("Content-Type", "application/octet-stream");
  ]

(* HomeKit Accessory Protocol, table 5-5. *)
let refusal = function
  | "\002" -> "wrong PIN"
  | "\003" -> "too many tries; wait and try again"
  | "\004" -> "it is paired with too many devices"
  | "\005" -> "too many tries"
  | "\006" -> "it is not pairing now"
  | "\007" -> "it is busy pairing with another device"
  | _ -> "unknown error"

let exchange connection path items =
  let* answer =
    Connection.request connection ~headers ~body:(Tlv8.encode items) "POST" path
  in
  match Tlv8.decode answer.body with
  | Error `Tlv8_truncated -> Error (`Pairing_malformed "truncated")
  | Ok items -> (
      match Tlv8.find Tlv8.Error items with
      | Some code -> Error (`Pairing_refused (refusal code))
      | None -> Ok items)

let required tag name items =
  match Tlv8.find tag items with
  | Some v -> Ok v
  | None -> Error (`Pairing_malformed ("no " ^ name))

type pin_requested = { salt : string; server_public : string }

let request_pin connection =
  let* (_ : Connection.message) =
    Connection.request connection ~headers "POST" "/pair-pin-start"
  in
  let* items =
    exchange connection "/pair-setup"
      [ (Tlv8.Method, "\000"); (Tlv8.State, "\001") ]
  in
  let* salt = required Tlv8.Salt "salt" items in
  let* server_public = required Tlv8.Public_key "public key" items in
  Ok { salt; server_public }

let equal_secrets a b =
  String.length a = String.length b
  && Digestif.SHA512.(equal (digest_string a) (digest_string b))

let identifier () =
  let r = hex (Mirage_crypto_rng.generate 16) in
  String.uppercase_ascii
    (String.concat "-"
       [
         String.sub r 0 8;
         String.sub r 8 4;
         String.sub r 12 4;
         String.sub r 16 4;
         String.sub r 20 12;
       ])

let finish connection { salt; server_public } ~pin =
  let client = Srp.client ~secret:(Mirage_crypto_rng.generate 32) in
  let* srp =
    match
      Srp.answer client ~user:"Pair-Setup" ~password:pin ~salt ~server_public
    with
    | Ok a -> Ok a
    | Error `Srp_bad_server_public -> Error `Pairing_forged
  in
  let* items =
    exchange connection "/pair-setup"
      [
        (Tlv8.State, "\003");
        (Tlv8.Public_key, Srp.public client);
        (Tlv8.Proof, srp.proof);
      ]
  in
  let* server_proof = required Tlv8.Proof "proof" items in
  if not (equal_secrets server_proof srp.server_proof) then
    Error `Pairing_forged
  else
    let key = srp.session_key in
    let secret, public = Ed25519.generate () in
    let public = Ed25519.pub_to_octets public in
    let id = identifier () in
    let signed =
      Hap.derive ~salt:"Pair-Setup-Controller-Sign-Salt"
        ~info:"Pair-Setup-Controller-Sign-Info" key
      ^ id ^ public
    in
    let seal_key =
      Hap.derive ~salt:"Pair-Setup-Encrypt-Salt" ~info:"Pair-Setup-Encrypt-Info"
        key
    in
    let sealed =
      Hap.seal ~key:seal_key ~label:"PS-Msg05"
        (Tlv8.encode
           [
             (Tlv8.Identifier, id);
             (Tlv8.Public_key, public);
             (Tlv8.Signature, Ed25519.sign ~key:secret signed);
           ])
    in
    let* items =
      exchange connection "/pair-setup"
        [ (Tlv8.State, "\005"); (Tlv8.Encrypted_data, sealed) ]
    in
    let* sealed = required Tlv8.Encrypted_data "encrypted data" items in
    match Hap.unseal ~key:seal_key ~label:"PS-Msg06" sealed with
    | None -> Error `Pairing_forged
    | Some inner -> (
        let* inner =
          Result.map_error
            (fun `Tlv8_truncated -> `Pairing_malformed "truncated")
            (Tlv8.decode inner)
        in
        let* device_id = required Tlv8.Identifier "identifier" inner in
        let* device_public = required Tlv8.Public_key "public key" inner in
        let* signature = required Tlv8.Signature "signature" inner in
        match Ed25519.pub_of_octets device_public with
        | Error _ -> Error `Pairing_forged
        | Ok device_key ->
            let signed =
              Hap.derive ~salt:"Pair-Setup-Accessory-Sign-Salt"
                ~info:"Pair-Setup-Accessory-Sign-Info" key
              ^ device_id ^ device_public
            in
            if Ed25519.verify ~key:device_key signature ~msg:signed then
              Ok { id; secret; device_id; device_key }
            else Error `Pairing_forged)

type session = { write_key : string; read_key : string }
type verified = { shared : string }

let verify connection keys =
  let secret, public = X25519.gen_key () in
  let* items =
    exchange connection "/pair-verify"
      [ (Tlv8.State, "\001"); (Tlv8.Public_key, public) ]
  in
  let* device_public = required Tlv8.Public_key "public key" items in
  let* sealed = required Tlv8.Encrypted_data "encrypted data" items in
  match X25519.key_exchange secret device_public with
  | Error _ -> Error `Pairing_forged
  | Ok shared -> (
      let seal_key =
        Hap.derive ~salt:"Pair-Verify-Encrypt-Salt"
          ~info:"Pair-Verify-Encrypt-Info" shared
      in
      match Hap.unseal ~key:seal_key ~label:"PV-Msg02" sealed with
      | None -> Error `Pairing_forged
      | Some inner ->
          let* inner =
            Result.map_error
              (fun `Tlv8_truncated -> `Pairing_malformed "truncated")
              (Tlv8.decode inner)
          in
          let* device_id = required Tlv8.Identifier "identifier" inner in
          let* signature = required Tlv8.Signature "signature" inner in
          if
            not
              (String.equal device_id keys.device_id
              && Ed25519.verify ~key:keys.device_key signature
                   ~msg:(device_public ^ device_id ^ public))
          then Error `Pairing_forged
          else
            let proof =
              Hap.seal ~key:seal_key ~label:"PV-Msg03"
                (Tlv8.encode
                   [
                     (Tlv8.Identifier, keys.id);
                     ( Tlv8.Signature,
                       Ed25519.sign ~key:keys.secret
                         (public ^ keys.id ^ device_public) );
                   ])
            in
            let* (_ : Tlv8.t) =
              exchange connection "/pair-verify"
                [ (Tlv8.State, "\003"); (Tlv8.Encrypted_data, proof) ]
            in
            let derive info = Hap.derive ~salt:"Control-Salt" ~info shared in
            Connection.encrypt connection
              ~write_key:(derive "Control-Write-Encryption-Key")
              ~read_key:(derive "Control-Read-Encryption-Key");
            Ok { shared })

let channel_keys { shared } ~salt ~write ~read =
  {
    write_key = Hap.derive ~salt ~info:write shared;
    read_key = Hap.derive ~salt ~info:read shared;
  }
