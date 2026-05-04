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

type card = {
  color : color;
  value : value;
}
(** A single Uno card. *)

val create_deck : unit -> card list
(** [create_deck ()] returns an unshuffled Uno deck of 76 cards, with one 0 and
    two each of 1-9 per color. *)

val color_to_string : color -> string
(** [color_to_string c] returns a one character string for [c].*)

val value_to_string : value -> string
(** [value_to_string v] returns a string for [v]. *)

val card_to_string : card -> string
(** [card_to_string c] returns a short string for [c]. *)

val card_of_string : string -> card
(** [card_of_string s] parses a wire-style card code. Raises [Failure] on bad
    input. *)
