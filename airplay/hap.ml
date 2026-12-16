module Chacha = Mirage_crypto.Chacha20

let derive ~salt ~info secret =
  let hmac ~key s = Digestif.SHA512.(to_raw_string (hmac_string ~key s)) in
  (* One block of SHA-512 is 64 bytes, more than the 32 taken. *)
  let prk = hmac ~key:salt secret in
  String.sub (hmac ~key:prk (info ^ "\001")) 0 32

(* A nonce of 8 bytes or a counter goes after 4 zero bytes. *)
let nonce eight = "\000\000\000\000" ^ eight

let seal ~key ~label message =
  Chacha.authenticate_encrypt ~key:(Chacha.of_secret key) ~nonce:(nonce label)
    message

let unseal ~key ~label message =
  if String.length message < Chacha.tag_size then None
  else
    Chacha.authenticate_decrypt ~key:(Chacha.of_secret key) ~nonce:(nonce label)
      message

module Channel = struct
  type direction = { key : Chacha.key; mutable count : int64 }
  type t = { out : direction; incoming : direction }

  let create ~write_key ~read_key =
    {
      out = { key = Chacha.of_secret write_key; count = 0L };
      incoming = { key = Chacha.of_secret read_key; count = 0L };
    }

  let largest_frame = 1024
  let header_size = 2

  let counter d =
    let b = Bytes.create 8 in
    Bytes.set_int64_le b 0 d.count;
    d.count <- Int64.succ d.count;
    nonce (Bytes.to_string b)

  let write t data =
    let b = Buffer.create (String.length data + 64) in
    let rec frames offset =
      if offset < String.length data then (
        let len = Int.min largest_frame (String.length data - offset) in
        let header = Bytes.create header_size in
        Bytes.set_uint16_le header 0 len;
        let header = Bytes.to_string header in
        let nonce = counter t.out in
        Buffer.add_string b header;
        Buffer.add_string b
          (Chacha.authenticate_encrypt ~key:t.out.key ~nonce ~adata:header
             (String.sub data offset len));
        frames (offset + len))
    in
    frames 0;
    Buffer.contents b

  let payload_size header = String.get_uint16_le header 0 + Chacha.tag_size

  let read t ~header payload =
    let nonce = counter t.incoming in
    Chacha.authenticate_decrypt ~key:t.incoming.key ~nonce ~adata:header payload
end
