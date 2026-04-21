open Card

type direction = Clockwise | CounterClockwise

type player = {
  name : string;
  hand : card list;
}

type state = {
  players        : player array;
  current_player : int;
  direction      : direction;
  draw_pile      : card list;
  discard_pile   : card list;
}

val init_game : string list -> state