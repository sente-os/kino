(** Subtitles in files beside a film, as MediaPlayer finds them: in the film's
    folder, named as it is. *)

type format = Subrip | Webvtt | Ass

type file = {
  name : string;
  format : format;
  language : string option;
      (** From its name, as [en] in [Film.en.srt] or [pt-BR] in
          [Film.pt-BR.srt]. *)
  note : string option;
      (** The rest of what its name adds to the film's, as [forced] in
          [Film.en.forced.srt]. *)
}

val find : film:string -> string list -> file list
(** Of the names of the files in a film's folder, those of the film's subtitles,
    in the order of their names: each is the film's name without its extension,
    then [.srt], [.vtt], [.ass] or [.ssa], maybe with more between, each part
    after a dot. Case is ignored. *)

val read : format -> string -> Cues.cue list
(** The cues of a file of the format, from its bytes: UTF-8 or UTF-16, with or
    without a byte order mark, or else Windows-1251 or Windows-1252, as
    {!Encoding.to_utf_8} reads them. A cue that cannot be read is left out. *)
