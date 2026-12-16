type tag =
  | Method
  | Identifier
  | Salt
  | Public_key
  | Proof
  | Encrypted_data
  | State
  | Error
  | Signature
  | Flags
  | Other of int

type t = (tag * string) list

(* HomeKit Accessory Protocol, table 5-6. *)
let to_int = function
  | Method -> 0x00
  | Identifier -> 0x01
  | Salt -> 0x02
  | Public_key -> 0x03
  | Proof -> 0x04
  | Encrypted_data -> 0x05
  | State -> 0x06
  | Error -> 0x07
  | Signature -> 0x0a
  | Flags -> 0x13
  | Other n -> n

let of_int = function
  | 0x00 -> Method
  | 0x01 -> Identifier
  | 0x02 -> Salt
  | 0x03 -> Public_key
  | 0x04 -> Proof
  | 0x05 -> Encrypted_data
  | 0x06 -> State
  | 0x07 -> Error
  | 0x0a -> Signature
  | 0x13 -> Flags
  | n -> Other n

let largest_item = 255

let encode items =
  let b = Buffer.create 256 in
  let add_item tag part =
    Buffer.add_uint8 b (to_int tag);
    Buffer.add_uint8 b (String.length part);
    Buffer.add_string b part
  in
  List.iter
    (fun (tag, value) ->
      let n = String.length value in
      if n = 0 then add_item tag ""
      else
        let rec parts offset =
          if offset < n then (
            let len = Int.min largest_item (n - offset) in
            add_item tag (String.sub value offset len);
            parts (offset + len))
        in
        parts 0)
    items;
  Buffer.contents b

let decode s =
  let n = String.length s in
  (* An item follows the one before it as part of the same value when both
     have the same tag and the one before is full. *)
  let rec items offset continues acc =
    if offset = n then Ok (List.rev acc)
    else if offset + 2 > n then Error `Tlv8_truncated
    else
      let tag = String.get_uint8 s offset in
      let len = String.get_uint8 s (offset + 1) in
      if offset + 2 + len > n then Error `Tlv8_truncated
      else
        let part = String.sub s (offset + 2) len in
        let acc =
          match acc with
          | (previous, value) :: rest when continues && to_int previous = tag ->
              (previous, value ^ part) :: rest
          | _ -> (of_int tag, part) :: acc
        in
        items (offset + 2 + len) (len = largest_item) acc
  in
  items 0 false []

let find tag items =
  List.find_map
    (fun (t, value) -> if to_int t = to_int tag then Some value else None)
    items
