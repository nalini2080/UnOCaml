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
  discard_pile : card list; (* head = current top card *)
}
(** AF: [state] represents a snapshot of an in-progress UNO game.
    [players.(current_player)] is always the active player. [draw_pile] is the
    remaining draw deck. [discard_pile] is cards played so far, top = last
    played. RI: [current_player] in [0, Array.length players - 1].
    [discard_pile] is non-empty (there is always a top card). All cards in hands
    and draw_pile are valid cards. *)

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
    match (remaining, k) with
    | _, 0 -> (List.rev acc, remaining)
    | [], _ -> failwith "Not enough cards to deal"
    | c :: rest, _ -> aux (c :: acc) rest (k - 1)
  in
  aux [] deck n

(** [init_game names] builds a fresh shuffled game state for the given player
    names. Each player is dealt 7 cards. The top card of the discard pile is
    flipped. *)
let init_game (names : string list) : state =
  Random.self_init ();
  let deck = create_deck () |> shuffle in

  (* Deal 7 cards to each player in order *)
  let rec deal_all names deck =
    match names with
    | [] -> ([], deck)
    | name :: rest ->
        let hand, deck' = deal 7 deck in
        let players, deck'' = deal_all rest deck' in
        ({ name; hand } :: players, deck'')
  in
  let players, deck_after_deal = deal_all names deck in

  (* Flip first card to start the discard pile *)
  let first_card, draw_pile =
    match deck_after_deal with
    | [] -> failwith "Deck exhausted before flipping top card"
    | c :: rest -> (c, rest)
  in

  {
    players = Array.of_list players;
    current_player = 0;
    direction = Clockwise;
    draw_pile;
    discard_pile = [ first_card ];
  }

(** [playable_cards hand top_card] filters out a list of cards that the player
    can play based on their [hand] and [top_card] *)
let playable_cards (hand : card list) (top_card : card) : card list =
  List.filter
    (fun c -> c.color = top_card.color || c.value = top_card.value)
    hand

(** [print_hand hand] prints the [hand], list of cards that the player currently
    has in their hand, to the console. *)
let print_hand (hand : card list) : unit =
  print_endline "Your hand:";
  List.iteri (fun i c -> Printf.printf "  [%d] %s\n" i (card_to_string c)) hand

(** [print_playable playable top_card] prints [playable], the list of cards that
    the player can play based on the [top_card] *)
let print_playable (playable : card list) (top_card : card) : unit =
  if playable = [] then
    print_endline
      "No playable cards. Please draw one card and play it if you can."
  else begin
    print_endline "Playable cards:";
    List.iter (fun c -> Printf.printf "  %s\n" (card_to_string c)) playable
  end

(** [prompt_and_play top_card player] controls a players actions and valid moves
    while prompting actions in the console. This is based on the [player] whose
    turn it is and the [top_card] which determines which further cards can be
    played. Returns [None] to mean "draw a card" (or when there are no playable
    cards). *)
let rec prompt_and_play (top_card : card) (player : player) : card option =
  Printf.printf "\n--- %s's turn ---\n" player.name;
  Printf.printf "Top card: %s\n\n" (card_to_string top_card);
  print_hand player.hand;
  print_newline ();
  let playable = playable_cards player.hand top_card in
  print_playable playable top_card;
  print_newline ();
  if playable = [] then None
  else (
    print_string
      "Enter a card to play in format first letter of the color capitalized \
       and the number (ex. R5, B0) or 'draw': ";
    let input = String.trim (input_line stdin) in
    (* Compare commands in a case-insensitive way so "draw", "Draw", and
       "DRAW" all mean the same thing. Card codes stay case-sensitive (R5). *)
    let lowered = String.lowercase_ascii input in
    if lowered = "draw" then None
    else
      match List.find_opt (fun c -> card_to_string c = input) playable with
      | Some _ as result -> result
      | None ->
          Printf.printf "  '%s' is not a valid card. Please try again.\n" input;
          prompt_and_play top_card player)

(** [next_player state] determines the next player based on which direction the
    round is going in. *)
let next_player (state : state) : int =
  let n = Array.length state.players in
  match state.direction with
  | Clockwise -> (state.current_player + 1) mod n
  | CounterClockwise -> (state.current_player - 1 + n) mod n

(** [remove_card hand card] removes [card] from the [hand]. *)
let remove_card (hand : card list) (card : card) : card list =
  let rec aux acc = function
    | [] -> List.rev acc
    | c :: rest -> if c = card then List.rev acc @ rest else aux (c :: acc) rest
  in
  aux [] hand

(** [game_loop state] controls the Uno game logic based on the [state] field. *)
let rec game_loop (state : state) : unit =
  let top_card = List.hd state.discard_pile in
  let player = state.players.(state.current_player) in
  match prompt_and_play top_card player with
  | None -> (
      match state.draw_pile with
      | [] ->
          print_endline "Draw pile is empty.";
          game_loop state
      | drawn :: rest ->
          let new_hand = drawn :: player.hand in
          state.players.(state.current_player) <-
            { player with hand = new_hand };
          (* Turn advances after a draw; report who drew and who goes next. *)
          let next_idx = next_player state in
          let next_name = state.players.(next_idx).name in
          Printf.printf "%s drew a card.\n" player.name;
          Printf.printf "Next turn: %s.\n\n" next_name;
          game_loop
            { state with draw_pile = rest; current_player = next_idx })
  | Some card ->
      let new_hand = remove_card player.hand card in
      state.players.(state.current_player) <- { player with hand = new_hand };
      let card_str = card_to_string card in
      Printf.printf "%s played %s.\n" player.name card_str;
      Printf.printf "Top card is now %s.\n" card_str;
      if new_hand = [] then Printf.printf "%s wins!\n" player.name
      else
        let next_idx = next_player state in
        let next_name = state.players.(next_idx).name in
        Printf.printf "Next turn: %s.\n\n" next_name;
        game_loop
          {
            state with
            discard_pile = card :: state.discard_pile;
            current_player = next_idx;
          }
