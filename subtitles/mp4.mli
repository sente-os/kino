(** The subtitles of an MP4 or QuickTime file, which the Media Kit leaves out:
    its tracks of 3GPP timed text, as [mov_text] is. *)

type t
(** Where its tracks' tables are: no bytes of it are kept, so that it serves any
    {!Source.t} of the same file. *)

type error =
  | Not_mp4
  | Damaged  (** It ends before its tracks are read, or says nonsense. *)

val error_to_string : error -> string
val read : Source.t -> (t, error) result

val tracks : t -> Track.t list
(** Its tracks of timed text, in its order. None is [default], as MP4 has no
    such mark. *)

val cues : Source.t -> t -> Track.t -> Cues.cue list
(** The track's cues. A sample that says nothing, as one between two cues does,
    or that cannot be read, is left out. *)
