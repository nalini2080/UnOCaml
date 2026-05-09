(** The color of an Uno card. *)
type color =
  | Red
  | Green
  | Blue
  | Yellow
  | Wild

(** The value of an Uno card. *)
type value =
  | Number of int
  | DrawTwo
  | DrawFour
  | Reverse
  | Skip
  | WildCard

type card = {
  color : color;
  value : value;
}
(** A single Uno card. *)

val create_deck : unit -> card list
(** [create_deck ()] returns an unshuffled Uno deck. Contains one 0, two each of
    1-9, two DrawTwo, two Reverse, and two Skip per color, plus four DrawFour
    wilds. *)

val color_to_string : color -> string
(** [color_to_string c] returns a one character string for [c].*)

val value_to_string : value -> string
(** [value_to_string v] returns a string for [v]. *)

val card_to_string : card -> string
(** [card_to_string c] returns a short string for [c]. *)

val card_of_string : string -> card
(** [card_of_string s] parses a wire-style card code. Raises [Failure] on bad
    input. *)
