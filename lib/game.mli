open Card

type direction =
  | Clockwise
  | CounterClockwise

type player = {
  name : string;
  hand : card list;
}

type state = {
  players : player array;
  current_player : int;
  direction : direction;
  draw_pile : card list;
  discard_pile : card list;
}

val init_game : string list -> state
val game_loop : state -> unit
val prompt_and_play : card -> player -> card option
val playable_cards : Card.card list -> Card.card -> Card.card list
val remove_card : Card.card list -> Card.card -> Card.card list
val next_player : state -> int
