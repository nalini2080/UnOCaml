(** Messages exchanged between the two players over TCP. *)
type message =
  | Play of Card.card  (** The active player is playing this card. *)
  | Draw  (** The active player has no playable card and must draw. *)
  | StateSync of Game.state
      (** Host broadcasts the authoritative game state after every turn. *)
  | GameOver of string  (** The named player has won. *)
  | UnoStart of string * string
      (** Host announces UNO challenge: target player name and challenge word.
      *)
  | UnoResponse of string
      (** A player reports they typed this word in the UNO challenge. *)
  | UnoSafe of string * string
      (** UNO player typed first: player name and word. *)
  | UnoCaught of string * string * string
      (** Opponent typed first: opponent, UNO target, and challenge word. *)
  | ChooseColor of Card.color

val message_to_string : message -> string
(** [message_to_string msg] serialises [msg] to a single newline-terminated line
    suitable for transmission over a socket. *)

val message_of_string : string -> message
(** [message_of_string s] parses [s] back into a [message]. Raises [Failure]
    with a descriptive message on bad input. *)

val state_to_str : Game.state -> string
(** [state_to_str st] serialises [st] to a string for transmission. *)

val state_of_str : string -> Game.state
(** [state_of_str s] parses [s] back into a [state]. Raises [Failure] on bad
    input. *)
