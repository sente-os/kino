(** What a subtitle says: its lines, each of runs of plain, italic or bold text.
*)

type run = { text : string; italic : bool; bold : bool }
type line = run list

type t = line list
(** No line is empty, and none begins or ends with a space. *)

val of_markup : string -> t
(** SubRip's and WebVTT's text. Lines are apart by newlines; [<i>] and [<b>] and
    their ends are kept, every other tag is dropped, and [&amp;], [&lt;], [&gt;]
    and [&nbsp;] are read. An ASS override, such as [{\i1}], is read as in
    {!of_ass}, as some SubRip files have them. *)

val of_ass : string -> t
(** An ASS or SSA event's text. [{\i1}], [{\b1}] and their ends are kept, and
    every other override dropped; [\N] begins a line, [\n] and [\h] are spaces,
    and what a drawing ([{\p1}]) draws is left out. *)

val of_plain : string -> t
(** Text without markup, lines apart by newlines, as 3GPP timed text is. *)

val to_string : t -> string
(** The lines, apart by newlines, without their styles. *)
