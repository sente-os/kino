(** A track of subtitles in a film's own file. *)

type t = {
  number : int;  (** Its number in the file, as the file counts its tracks. *)
  language : string option;
      (** As the file writes it: an ISO 639-2 code, such as [rus], or a BCP 47
          tag, such as [pt-BR]. *)
  name : string option;  (** Its title, such as [SDH]. *)
  default : bool;  (** Shown unless a person chooses otherwise. *)
  forced : bool;  (** Of what is said in another language alone. *)
}
