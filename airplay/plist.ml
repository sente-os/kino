type t =
  | Bool of bool
  | Int of int
  | Real of float
  | Date of Ptime.t
  | String of string
  | Data of string
  | Array of t list
  | Dict of (string * t) list

type error = [ `Plist_malformed of string ]

let error_to_string (`Plist_malformed why) = "malformed property list: " ^ why

(* A date is seconds since 2001-01-01, which is this many after 1970's. *)
let epoch_2001 = 978_307_200
let header = "bplist00"
let trailer_size = 32

(* Bytes enough to write [n] as an unsigned integer. *)
let width n = if n < 0x100 then 1 else if n < 0x10000 then 2 else 4

let add_uint b ~width n =
  match width with
  | 1 -> Buffer.add_uint8 b n
  | 2 -> Buffer.add_uint16_be b n
  | 4 -> Buffer.add_int32_be b (Int32.of_int n)
  | _ -> Buffer.add_int64_be b (Int64.of_int n)

let is_ascii s = String.for_all (fun c -> Char.code c < 0x80) s

let utf_16be s =
  let b = Buffer.create (2 * String.length s) in
  let rec go i =
    if i < String.length s then (
      let d = String.get_utf_8_uchar s i in
      Buffer.add_utf_16be_uchar b (Uchar.utf_decode_uchar d);
      go (i + Uchar.utf_decode_length d))
  in
  go 0;
  Buffer.contents b

let encode value =
  (* Objects are written in the order they are numbered: a container before
     what it holds, so the top object is number 0. *)
  let objects = ref [] in
  let count = ref 0 in
  let rec number v =
    let index = !count in
    incr count;
    let slot = ref (`Leaf v) in
    objects := (index, slot) :: !objects;
    (match v with
    | Array items -> slot := `Array (List.map number items)
    | Dict pairs ->
        let keys = List.map (fun (k, _) -> number (String k)) pairs in
        let values = List.map (fun (_, v) -> number v) pairs in
        slot := `Dict (keys, values)
    | Bool _ | Int _ | Real _ | Date _ | String _ | Data _ -> ());
    index
  in
  let (_ : int) = number value in
  let ref_width = width !count in
  let b = Buffer.create 256 in
  Buffer.add_string b header;
  let marker kind len =
    if len < 15 then Buffer.add_uint8 b ((kind lsl 4) lor len)
    else (
      Buffer.add_uint8 b ((kind lsl 4) lor 0xf);
      let w = width len in
      Buffer.add_uint8 b (0x10 lor match w with 1 -> 0 | 2 -> 1 | _ -> 2);
      add_uint b ~width:w len)
  in
  let refs indices = List.iter (add_uint b ~width:ref_width) indices in
  let offsets =
    List.rev_map
      (fun (_, slot) ->
        let offset = Buffer.length b in
        (match !slot with
        | `Array items ->
            marker 0xa (List.length items);
            refs items
        | `Dict (keys, values) ->
            marker 0xd (List.length keys);
            refs keys;
            refs values
        | `Leaf (Bool false) -> Buffer.add_uint8 b 0x08
        | `Leaf (Bool true) -> Buffer.add_uint8 b 0x09
        | `Leaf (Int n) ->
            if n >= 0 && n < 0x100 then (
              Buffer.add_uint8 b 0x10;
              Buffer.add_uint8 b n)
            else if n >= 0 && n < 0x10000 then (
              Buffer.add_uint8 b 0x11;
              Buffer.add_uint16_be b n)
            else if n >= 0 && n < 0x1_0000_0000 then (
              Buffer.add_uint8 b 0x12;
              Buffer.add_int32_be b (Int32.of_int n))
            else (
              Buffer.add_uint8 b 0x13;
              Buffer.add_int64_be b (Int64.of_int n))
        | `Leaf (Real x) ->
            Buffer.add_uint8 b 0x23;
            Buffer.add_int64_be b (Int64.bits_of_float x)
        | `Leaf (Date d) ->
            Buffer.add_uint8 b 0x33;
            let seconds = Ptime.Span.to_float_s (Ptime.to_span d) in
            Buffer.add_int64_be b
              (Int64.bits_of_float (seconds -. Float.of_int epoch_2001))
        | `Leaf (Data s) ->
            marker 0x4 (String.length s);
            Buffer.add_string b s
        | `Leaf (String s) when is_ascii s ->
            marker 0x5 (String.length s);
            Buffer.add_string b s
        | `Leaf (String s) ->
            let units = utf_16be s in
            marker 0x6 (String.length units / 2);
            Buffer.add_string b units
        | `Leaf (Array _ | Dict _) ->
            assert false (* [number] replaced every container's slot. *));
        offset)
      !objects
  in
  let table = Buffer.length b in
  let offset_width = width table in
  List.iter (add_uint b ~width:offset_width) offsets;
  Buffer.add_string b (String.make 6 '\000');
  Buffer.add_uint8 b offset_width;
  Buffer.add_uint8 b ref_width;
  Buffer.add_int64_be b (Int64.of_int !count);
  Buffer.add_int64_be b 0L;
  Buffer.add_int64_be b (Int64.of_int table);
  Buffer.contents b

let malformed why = Error (`Plist_malformed why)
let ( let* ) = Result.bind

let decode s =
  let n = String.length s in
  let read_uint offset width =
    if offset < 0 || offset + width > n then malformed "out of bounds"
    else
      match width with
      | 1 -> Ok (String.get_uint8 s offset)
      | 2 -> Ok (String.get_uint16_be s offset)
      | 4 -> Ok (Int32.to_int (String.get_int32_be s offset) land 0xffff_ffff)
      | 8 ->
          let v = String.get_int64_be s offset in
          if
            Int64.compare v 0L < 0 || Int64.compare v (Int64.of_int max_int) > 0
          then malformed "integer too wide"
          else Ok (Int64.to_int v)
      | _ -> malformed "integer width"
  in
  if
    n < String.length header + trailer_size
    || not (String.equal (String.sub s 0 (String.length header)) header)
  then malformed "not bplist00"
  else
    let t = n - trailer_size in
    let* offset_width = read_uint (t + 6) 1 in
    let* ref_width = read_uint (t + 7) 1 in
    let* count = read_uint (t + 8) 8 in
    let* top = read_uint (t + 16) 8 in
    let* table = read_uint (t + 24) 8 in
    if count > n || table + (count * offset_width) > t then
      malformed "offset table out of bounds"
    else
      (* An object several refer to is read once. *)
      let read = Array.make count None in
      let rec obj index ~seen =
        if index >= count then malformed "object out of range"
        else if List.mem index seen then malformed "object refers to itself"
        else
          match read.(index) with
          | Some v -> Ok v
          | None ->
              let* v = read_object index ~seen:(index :: seen) in
              read.(index) <- Some v;
              Ok v
      and read_object index ~seen =
        let* offset = read_uint (table + (index * offset_width)) offset_width in
        let* m = read_uint offset 1 in
        let kind = m lsr 4 and low = m land 0xf in
        (* A length of 15 or more follows the marker as an integer object. *)
        let length () =
          if low < 15 then Ok (low, offset + 1)
          else
            let* im = read_uint (offset + 1) 1 in
            let w = 1 lsl (im land 0xf) in
            let* len = read_uint (offset + 2) w in
            Ok (len, offset + 2 + w)
        in
        let bytes start len =
          if len < 0 || start + len > t then malformed "data out of bounds"
          else Ok (String.sub s start len)
        in
        let children start len =
          List.init len (fun i -> start + (i * ref_width))
          |> List.fold_left
               (fun acc at ->
                 let* acc = acc in
                 let* child = read_uint at ref_width in
                 Ok (child :: acc))
               (Ok [])
          |> Result.map List.rev
        in
        let values indices =
          List.fold_left
            (fun acc i ->
              let* acc = acc in
              let* v = obj i ~seen in
              Ok (v :: acc))
            (Ok []) indices
          |> Result.map List.rev
        in
        match kind with
        | 0x0 when low = 0x8 -> Ok (Bool false)
        | 0x0 when low = 0x9 -> Ok (Bool true)
        | 0x1 when low <= 3 ->
            let w = 1 lsl low in
            if w = 8 then
              if offset + 9 > t then malformed "integer out of bounds"
              else Ok (Int (Int64.to_int (String.get_int64_be s (offset + 1))))
            else
              let* v = read_uint (offset + 1) w in
              Ok (Int v)
        | 0x2 when low = 2 ->
            if offset + 5 > t then malformed "real out of bounds"
            else
              Ok
                (Real (Int32.float_of_bits (String.get_int32_be s (offset + 1))))
        | 0x2 when low = 3 ->
            if offset + 9 > t then malformed "real out of bounds"
            else
              Ok
                (Real (Int64.float_of_bits (String.get_int64_be s (offset + 1))))
        | 0x3 when low = 3 -> (
            if offset + 9 > t then malformed "date out of bounds"
            else
              let since_2001 =
                Int64.float_of_bits (String.get_int64_be s (offset + 1))
              in
              match
                Ptime.of_float_s (since_2001 +. Float.of_int epoch_2001)
              with
              | Some d -> Ok (Date d)
              | None -> malformed "date out of range")
        | 0x4 ->
            let* len, start = length () in
            let* d = bytes start len in
            Ok (Data d)
        | 0x5 ->
            let* len, start = length () in
            let* d = bytes start len in
            Ok (String d)
        | 0x6 ->
            let* len, start = length () in
            let* units = bytes start (2 * len) in
            let b = Buffer.create len in
            let rec go i =
              if i >= String.length units then Ok (Buffer.contents b)
              else
                let d = String.get_utf_16be_uchar units i in
                if Uchar.utf_decode_is_valid d then (
                  Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar d);
                  go (i + Uchar.utf_decode_length d))
                else malformed "invalid UTF-16"
            in
            let* text = go 0 in
            Ok (String text)
        | 0xa ->
            let* len, start = length () in
            let* indices = children start len in
            let* items = values indices in
            Ok (Array items)
        | 0xd ->
            let* len, start = length () in
            let* keys = children start len in
            let* vals = children (start + (len * ref_width)) len in
            let* keys = values keys in
            let* vals = values vals in
            let rec pair ks vs acc =
              match (ks, vs) with
              | String k :: ks, v :: vs -> pair ks vs ((k, v) :: acc)
              | [], [] -> Ok (Dict (List.rev acc))
              | _ -> malformed "dictionary key is not a string"
            in
            pair keys vals []
        | _ -> malformed (Printf.sprintf "unknown object 0x%02x" m)
      in
      obj top ~seen:[]

let member key = function
  | Dict pairs ->
      List.find_map
        (fun (k, v) -> if String.equal k key then Some v else None)
        pairs
  | Bool _ | Int _ | Real _ | Date _ | String _ | Data _ | Array _ -> None

let number = function
  | Int n -> Some (Float.of_int n)
  | Real x -> Some x
  | Bool _ | Date _ | String _ | Data _ | Array _ | Dict _ -> None
