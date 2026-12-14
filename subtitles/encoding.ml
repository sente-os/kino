let characters s =
  let rec go i found =
    if i >= String.length s then Array.of_list (List.rev found)
    else
      let d = String.get_utf_8_uchar s i in
      go (i + Uchar.utf_decode_length d) (Uchar.utf_decode_uchar d :: found)
  in
  go 0 []

(* Unicode's mapping tables, CP1251.TXT and CP1252.TXT: what lies from 0x80
   up to 0xC0 in Windows-1251, and up to 0xA0 in Windows-1252. Above, the
   first is А to я in order, and the second Latin-1 itself. *)
let windows_1251_low =
  characters
    "ЂЃ‚ѓ„…†‡€‰Љ‹ЊЌЋЏђ‘’“”•–—\u{FFFD}™љ›њќћџ\u{00A0}ЎўЈ¤Ґ¦§Ё©Є«¬\u{00AD}®Ї°±Ііґµ¶·ё№є»јЅѕї"

let windows_1252_low =
  characters
    "€\u{FFFD}‚ƒ„…†‡ˆ‰Š‹Œ\u{FFFD}Ž\u{FFFD}\u{FFFD}‘’“”•–—˜™š›œ\u{FFFD}žŸ"

let windows_1251 byte =
  if byte < 0x80 then Uchar.of_int byte
  else if byte >= 0xC0 then Uchar.of_int (0x0410 + byte - 0xC0)
  else windows_1251_low.(byte - 0x80)

let windows_1252 byte =
  if byte < 0x80 || byte >= 0xA0 then Uchar.of_int byte
  else windows_1252_low.(byte - 0x80)

let utf_16 ~big s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i + 1 < String.length s then (
      let d =
        if big then String.get_utf_16be_uchar s i
        else String.get_utf_16le_uchar s i
      in
      Buffer.add_utf_8_uchar b (Uchar.utf_decode_uchar d);
      go (i + Uchar.utf_decode_length d))
  in
  go 2;
  Buffer.contents b

let single_byte code s =
  let b = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_utf_8_uchar b (code (Char.code c))) s;
  Buffer.contents b

(* A letter of Windows-1251 is from 0xC0 on, and a Cyrillic word's come
   together; Windows-1252's accented letters, there too, stand among ASCII
   ones. *)
let cyrillic s =
  let letter i = i >= 0 && i < String.length s && Char.code s.[i] >= 0xC0 in
  let letters = ref 0 and together = ref 0 in
  String.iteri
    (fun i _ ->
      if letter i then (
        incr letters;
        if letter (i - 1) || letter (i + 1) then incr together))
    s;
  !together * 2 > !letters

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.equal (String.sub s 0 (String.length prefix)) prefix

let to_utf_8 s =
  if starts_with "\xEF\xBB\xBF" s then String.sub s 3 (String.length s - 3)
  else if starts_with "\xFF\xFE" s then utf_16 ~big:false s
  else if starts_with "\xFE\xFF" s then utf_16 ~big:true s
  else if String.is_valid_utf_8 s then s
  else if cyrillic s then single_byte windows_1251 s
  else single_byte windows_1252 s
