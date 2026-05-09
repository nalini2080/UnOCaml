open Card

type direction =
  | Clockwise
  | CounterClockwise

type player = {
  name : string;
  hand : card list;
}

type uno_challenge = {
  target_player : string;
  word : string;
}

type state = {
  players : player array;
  current_player : int;
  direction : direction;
  draw_pile : card list;
  discard_pile : card list;
  uno_challenge : uno_challenge option;
  active_color : color option;
}

val init_game : string list -> state
val game_loop : state -> unit
val prompt_and_play : card -> player -> card option

val playable_cards :
  Card.card list -> Card.card -> color option -> Card.card list

val remove_card : Card.card list -> Card.card -> Card.card list
val next_player : state -> int
val random_uno_word : unit -> string
val maybe_start_uno_challenge : state -> player_name:string -> state

val resolve_uno_challenge :
  state -> responder:string -> typed_word:string -> state * string list

val card_counts_string : state -> string
val draw_n : int -> card list -> card list * card list
val find_player_index : player array -> string -> int option
val draw_up_to_two : Card.card list -> Card.card list * Card.card list
val shuffle : Card.card list -> Card.card list
val deal : int -> Card.card list -> Card.card list * Card.card list
val find_player_by_name : player array -> string -> player option
