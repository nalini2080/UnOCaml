(** Messages exchanged between the two players over TCP. *)
type message =
  | Play of Card.card  (** The active player is playing this card. *)
  | Draw  (** The active player has no playable card and must draw. *)
  | StateSync of Game.state
      (** Host broadcasts the authoritative game state after every turn. *)
  | GameOver of string  (** The named player has won. *)

val message_to_string : message -> string
(** [message_to_string msg] serialises [msg] to a single newline-terminated line
    suitable for transmission over a socket. *)

val message_of_string : string -> message
(** [message_of_string s] parses [s] back into a [message]. Raises [Failure]
    with a descriptive message on bad input. *)
