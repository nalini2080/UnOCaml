open Card

(** AF: [Clockwise] means play proceeds in increasing player index order.
    [CounterClockwise] means play proceeds in decreasing player index order. RI:
    None *)

type direction =
  | Clockwise
  | CounterClockwise

(** AF: A [player] represents a participant in the game with a [name] and a
    [hand] of cards currently held. RI: [name] is non-empty. [hand] contains
    only valid cards. *)

type player = {
  name : string;
  hand : card list;
}

(** AF: A [uno_challenge] represents an active UNO challenge where
    [target_player] is the player who must respond and [word] is the word both
    players race to type. RI: [target_player] matches the name of a player in
    the current game. [word] is non-empty. *)

type uno_challenge = {
  target_player : string;
  word : string;
}

type state = {
  players : player array;
  current_player : int;
  direction : direction;
  draw_pile : card list;
  discard_pile : card list; (* head = current top card *)
  uno_challenge : uno_challenge option;
  active_color : color option;
}
(** AF: [state] represents a snapshot of an in-progress UNO game.
    [players.(current_player)] is always the active player. [draw_pile] is the
    remaining draw deck. [discard_pile] is cards played so far, top = last
    played. RI: [current_player] in [0, Array.length players - 1].
    [discard_pile] is non-empty (there is always a top card). All cards in hands
    and draw_pile are valid cards. *)

(** [shuffle lst] returns a uniformly random permutation of [lst]. *)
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
    uno_challenge = None;
    active_color = None;
  }

(** [playable_cards hand top_card] filters out a list of cards that the player
    can play based on their [hand] and [top_card] *)
let playable_cards (hand : card list) (top_card : card)
    (active_color : color option) : card list =
  let effective_color =
    match active_color with
    | Some c -> c
    | None -> top_card.color
  in
  List.filter
    (fun c ->
      c.color = Wild || c.color = effective_color || c.value = top_card.value)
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
  let playable = playable_cards player.hand top_card None in
  print_playable playable top_card;
  print_newline ();
  if playable = [] then None
  else (
    print_string "Enter card or 'draw': ";
    let input = String.trim (input_line stdin) in
    (* Compare commands in a case-insensitive way so "draw", "Draw", and "DRAW"
       all mean the same thing. Card codes stay case-sensitive (R5). *)
    let input_lower = String.lowercase_ascii input in
    if input_lower = "draw" then None
    else if input_lower = "wild" then Some { color = Wild; value = WildCard }
    else
      let input_processed =
        if String.length input > 1 then
          String.make 1 (Char.uppercase_ascii input.[0])
          ^ String.make 1 (Char.uppercase_ascii input.[1])
          ^ String.sub input 2 (String.length input - 2)
        else if String.length input > 0 then
          String.make 1 (Char.uppercase_ascii input.[0])
        else input
      in
      let maybe_card =
        try Some (card_of_string input_processed) with _ -> None
      in
      match maybe_card with
      | None ->
          print_endline (input ^ " is not a valid card. Try again!");
          prompt_and_play top_card player
      | Some card ->
          if List.exists (fun c -> c = card) playable then Some card
          else (
            print_endline
              (card_to_string card ^ " is not playable right now. Try again!");
            prompt_and_play top_card player))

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

(* UNO reaction challenge: When a player is left with exactly one card, the game
   generates a random word to appear on the screen. Both players race to type
   it.

   If the UNO player types the word first, they are safe. If the opponent types
   it first, the UNO player draws up to two cards from the draw pile. *)

(** scans [players] left to right and returns the index of the first player
    whose [name] matches, or [None]. *)
let find_player_index (players : player array) (name : string) : int option =
  let n = Array.length players in
  let rec loop i =
    if i >= n then None
    else if players.(i).name = name then Some i
    else loop (i + 1)
  in
  loop 0

(** returns [Some p] for the first matching player, or [None] if no name
    matches. *)
let find_player_by_name (players : player array) (name : string) : player option
    =
  match find_player_index players name with
  | Some i -> Some players.(i)
  | None -> None

(** Small fixed list of words for the UNO challenge (no file I/O). A random pick
    means players cannot win by always typing "UNO" ahead of time. *)
let uno_words =
  [ "tiger"; "pizza"; "river"; "candle"; "rocket"; "button"; "violet" ]

(*TODO: ADD DICTIONARY INSTEAD OF SMALL LIST OF WORDS*)

(** randomly pick a word from [uno_words]. *)
let random_uno_word () : string =
  let idx = Random.int (List.length uno_words) in
  List.nth uno_words idx

(** print a short multi-line summary of how many cards each player holds. *)
let card_counts_string (state : state) : string =
  let lines =
    Array.to_list state.players
    |> List.map (fun p ->
        Printf.sprintf "%s: %d cards" p.name (List.length p.hand))
  in
  "Card counts:\n" ^ String.concat "\n" lines

(** Checks if the current player now has exactly one card. If so, starts a UNO
    challenge. *)
let maybe_start_uno_challenge (state : state) ~(player_name : string) : state =
  match find_player_by_name state.players player_name with
  | Some p when List.length p.hand = 1 ->
      {
        state with
        uno_challenge =
          Some { target_player = player_name; word = random_uno_word () };
      }
  | _ -> { state with uno_challenge = None }

(* Takes up to two cards from the draw pile. Returns (cards_drawn,
   remaining_pile). *)
let draw_up_to_two (draw_pile : card list) : card list * card list =
  match draw_pile with
  | c1 :: c2 :: rest -> ([ c1; c2 ], rest)
  | c1 :: [] -> ([ c1 ], [])
  | [] -> ([], [])

(** Applies the result of a UNO challenge. Either player is safe or has to draw
    2 cards *)
let resolve_uno_challenge (state : state) ~(responder : string)
    ~(typed_word : string) : state * string list =
  match state.uno_challenge with
  | None -> (state, [ "No active UNO challenge." ])
  | Some challenge ->
      if
        String.lowercase_ascii (String.trim typed_word)
        <> String.lowercase_ascii challenge.word
      then (state, [ "Incorrect word." ])
      else if responder = challenge.target_player then
        ( { state with uno_challenge = None },
          [
            Printf.sprintf "%s typed first!" responder;
            Printf.sprintf "%s is safe." responder;
          ] )
      else
        let players = Array.copy state.players in
        let target_idx = find_player_index players challenge.target_player in
        let state' =
          match target_idx with
          | None -> { state with uno_challenge = None }
          | Some i ->
              let drawn_cards, remaining_pile =
                draw_up_to_two state.draw_pile
              in
              let target = players.(i) in
              players.(i) <- { target with hand = drawn_cards @ target.hand };
              {
                state with
                players;
                draw_pile = remaining_pile;
                uno_challenge = None;
              }
        in
        ( state',
          [
            Printf.sprintf "%s typed first!" responder;
            Printf.sprintf "%s caught %s!" responder challenge.target_player;
            Printf.sprintf "%s draws 2 cards." challenge.target_player;
          ] )

(** [draw_n n pile] draws [n] cards from [pile], returning the drawn cards and
    the remaining pile. Draws as many as available if [pile] has fewer than [n].
*)
let draw_n (n : int) (pile : card list) : card list * card list =
  let rec aux acc remaining k =
    match (remaining, k) with
    | _, 0 | [], _ -> (List.rev acc, remaining)
    | c :: rest, _ -> aux (c :: acc) rest (k - 1)
  in
  aux [] pile n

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
          game_loop { state with draw_pile = rest; current_player = next_idx })
  | Some card ->
      let new_hand = remove_card player.hand card in
      state.players.(state.current_player) <- { player with hand = new_hand };
      let card_str = card_to_string card in
      Printf.printf "%s played %s.\n" player.name card_str;
      Printf.printf "Top card is now %s.\n" card_str;
      if new_hand = [] then Printf.printf "%s wins!\n" player.name
      else
        let new_direction =
          match card.value with
          | Reverse -> (
              match state.direction with
              | Clockwise -> CounterClockwise
              | CounterClockwise -> Clockwise)
          | _ -> state.direction
        in
        let state1 =
          {
            state with
            discard_pile = card :: state.discard_pile;
            direction = new_direction;
          }
        in
        let next_idx = next_player state1 in
        let state2 = { state1 with current_player = next_idx } in
        let final_state =
          match card.value with
          | Reverse ->
              let n = Array.length state2.players in
              if n = 2 then begin
                Printf.printf "%s is skipped!\n" state2.players.(next_idx).name;
                let skip_to = next_player state2 in
                { state2 with current_player = skip_to }
              end
              else state2
          | Skip ->
              Printf.printf "%s is skipped!\n" state2.players.(next_idx).name;
              let skip_to = next_player state2 in
              { state2 with current_player = skip_to }
          | DrawTwo ->
              let target = state2.players.(next_idx) in
              let drawn, pile' = draw_n 2 state2.draw_pile in
              let players = Array.copy state2.players in
              players.(next_idx) <- { target with hand = drawn @ target.hand };
              Printf.printf "%s draws 2 and is skipped!\n" target.name;
              let skip_to = next_player state2 in
              {
                state2 with
                players;
                draw_pile = pile';
                current_player = skip_to;
              }
          | _ -> state2
        in
        Printf.printf "Next turn: %s.\n\n"
          final_state.players.(final_state.current_player).name;
        game_loop final_state
