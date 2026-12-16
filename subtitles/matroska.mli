(** The subtitles of a Matroska or WebM file, which the Media Kit leaves out:
    SubRip, ASS and SSA, and WebVTT. *)

type t
(** What a file says of itself before its clusters, and its index: no bytes of
    it are kept, so that it serves any {!Source.t} of the same file. *)

type error =
  | Not_matroska
  | Damaged  (** It ends before its tracks are read, or says nonsense. *)

val error_to_string : error -> string
val read : Source.t -> (t, error) result

val tracks : t -> Track.t list
(** Its tracks of subtitles in text that is read here, in its order. A track a
    player is not to show, or that is compressed otherwise than by stripped
    headers, is left out. *)

val indexed : Source.t -> t -> Track.t -> Cues.cue list option
(** The track's cues, found by the file's index alone, where the index has an
    entry for each, as mkvmerge writes it; [None] where it has none, and they
    must be {!walk}ed to. *)

type place
(** Where a walk through the clusters is. *)

val start : t -> place option
(** The first cluster's, or [None] where there are none. *)

val walk :
  Source.t ->
  t ->
  Track.t ->
  place ->
  clusters:int ->
  Cues.cue list * place option
(** The track's cues in so many clusters from the place, and where the next
    begins, or [None] at the last. *)
