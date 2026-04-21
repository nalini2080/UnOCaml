open Card

type direction = Clockwise | CounterClockwise

type player = {
  name : string;
  hand : card list;
}

(** AF: [state] represents a snapshot of an in-progress UNO game.
        [players.(current_player)] is always the active player.
        [draw_pile] is the remaining draw deck.
        [discard_pile] is cards played so far, top = last played.
    RI: [current_player] in [0, Array.length players - 1].
        [discard_pile] is non-empty (there is always a top card).
        All cards in hands and draw_pile are valid cards. *)
type state = {
  players        : player array;
  current_player : int;
  direction      : direction;
  draw_pile      : card list;
  discard_pile   : card list; (* head = current top card *)
}

let shuffle (lst : card list) : card list =
  let arr = Array.of_list lst in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Random.int (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done;
  Array.to_list arr

(** [deal n deck] splits [deck] into a hand of [n] cards and the remainder. *)
let deal (n : int) (deck : card list) : card list * card list =
  let rec aux acc remaining k =
    match remaining, k with
    | _, 0            -> (List.rev acc, remaining)
    | [], _           -> failwith "Not enough cards to deal"
    | c :: rest, _    -> aux (c :: acc) rest (k - 1)
  in
  aux [] deck n

(** [init_game names] builds a fresh shuffled game state for the given player names.
    Each player is dealt 7 cards. The top card of the discard pile is flipped. *)
let init_game (names : string list) : state =
  Random.self_init ();
  let deck = create_deck () |> shuffle in

  (* Deal 7 cards to each player in order *)
  let rec deal_all names deck =
    match names with
    | [] -> ([], deck)
    | name :: rest ->
      let (hand, deck') = deal 7 deck in
      let (players, deck'') = deal_all rest deck' in
      ({ name; hand } :: players, deck'')
  in
  let (players, deck_after_deal) = deal_all names deck in

  (* Flip first card to start the discard pile *)
  let (first_card, draw_pile) =
    match deck_after_deal with
    | []       -> failwith "Deck exhausted before flipping top card"
    | c :: rest -> (c, rest)
  in

  {
    players        = Array.of_list players;
    current_player = 0;
    direction      = Clockwise;
    draw_pile;
    discard_pile   = [first_card];
  }