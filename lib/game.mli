open Card

type direction =
  | Clockwise
  | CounterClockwise  (** The direction in which turns move around the table. *)

type player = {
  name : string;
  hand : card list;
}
(** A player in the game, with a [name] and current [hand]. *)

type uno_challenge = {
  target_player : string;
  word : string;
}
(** In [uno_challenge], [target_player] is the player being challenged, and
    [word] is the word they must type correctly to be safe. *)

type state = {
  players : player array;
  current_player : int;
  direction : direction;
  draw_pile : card list;
  discard_pile : card list;
  uno_challenge : uno_challenge option;
  active_color : color option;
}
(** The [state] is the state of an Uno game where [players] stores all players
    in turn order. [current_player] is the index of the player whose turn it is.
    [direction] determines whether play moves clockwise or counterclockwise.
    [draw_pile] and [discard_pile] store the current card piles. [uno_challenge]
    is [Some challenge] if a challenge is active, and [None] otherwise.
    [active_color] stores the chosen color after a wild card is played. *)

val init_game : string list -> state
(** [init_game names] creates a new game state using the player names in
    [names]. Each player is dealt an initial hand, the draw pile is initialized,
    and the first discard card is chosen. *)

val game_loop : state -> unit
(** [game_loop st] runs the main local game loop starting from state [st]. *)

val prompt_and_play : card -> player -> card option
(** [prompt_and_play top_card player] prompts [player] to either play a card or
    draw. Returns [Some card] if the player chooses a valid playable card, and
    [None] if the player chooses to draw. *)

val playable_cards :
  Card.card list -> Card.card -> color option -> Card.card list
(** [playable_cards hand top_card active_color] returns the list of cards from
    [hand] that can legally be played on [top_card]. If [active_color] is
    [Some color], then that color determines what cards are playable instead of
    the color of [top_card]. *)

val remove_card : Card.card list -> Card.card -> Card.card list
(** [remove_card hand card] removes one occurrence of [card] from [hand]. If
    [card] is not in [hand], the original hand is returned. *)

val next_player : state -> int
(** [next_player st] returns the index of the next player according to the
    current player, direction, and number of players in [st]. *)

val random_uno_word : unit -> string
(** [random_uno_word ()] returns a random word used for an UNO challenge. *)

val maybe_start_uno_challenge : state -> player_name:string -> state
(** [maybe_start_uno_challenge st ~player_name] starts an UNO challenge if
    [player_name] has one card left. Otherwise, returns [st] unchanged. *)

val resolve_uno_challenge :
  state -> responder:string -> typed_word:string -> state * string list
(** [resolve_uno_challenge st ~responder ~typed_word] resolves the active UNO
    challenge using [typed_word] from [responder]. Returns the updated state and
    a list of messages describing the result. *)

val card_counts_string : state -> string
(** [card_counts_string st] returns a string summarizing how many cards each
    player currently has. *)

val draw_n : int -> card list -> card list * card list
(** [draw_n n pile] draws up to [n] cards from [pile]. Returns a pair
    [(drawn, remaining)], where [drawn] is the list of drawn cards and
    [remaining] is the rest of the pile. *)

val find_player_index : player array -> string -> int option
(** [find_player_index players name] returns [Some i] if the player with [name]
    is at index [i] in [players], and [None] if no such player exists. *)

val draw_up_to_two : Card.card list -> Card.card list * Card.card list
(** [draw_up_to_two pile] draws up to two cards from [pile]. Returns
    [(drawn, remaining)]. *)

val shuffle : Card.card list -> Card.card list
(** [shuffle cards] returns a shuffled version of [cards]. *)

val deal : int -> Card.card list -> Card.card list * Card.card list
(** [deal n cards] deals up to [n] cards from [cards]. Returns
    [(hand, remaining)], where [hand] contains the dealt cards and [remaining]
    contains the rest of the deck. *)

val find_player_by_name : player array -> string -> player option
(** [find_player_by_name players name] returns [Some player] if a player with
    [name] exists in [players], and [None] otherwise. *)
