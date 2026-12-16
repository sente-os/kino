(** The text of a file of subtitles, whatever it was written in. *)

val to_utf_8 : string -> string
(** UTF-8 as it is, without a byte order mark; UTF-16 by its byte order mark;
    and anything else as Windows-1251 where its letters outside ASCII mostly
    come together, as Cyrillic words' do, or else as Windows-1252, whose
    accented letters stand among ASCII ones. *)
