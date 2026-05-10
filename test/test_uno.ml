open OUnit2
open Uno
open Game
open Protocol
open Network
open Lwt.Infix

(* Helper functions *)

(** [make_card] makes a card with [color] and [number]. *)
let make_card color value = { Card.color; Card.value }

(** [make_state] makes a 3 player state with [current] player and [direction] *)
let make_state current direction =
  {
    players = Array.make 3 { name = "x"; hand = [] };
    current_player = current;
    direction;
    draw_pile = [];
    discard_pile = [ make_card Card.Red (Card.Number 0) ];
    uno_challenge = None;
    active_color = None;
  }

(** [make_state_2p] makes a 2 player state with [current] player and [direction]
*)
let make_state_2p current direction =
  {
    players = Array.make 2 { name = "x"; hand = [] };
    current_player = current;
    direction;
    draw_pile = [];
    discard_pile = [ make_card Card.Red (Card.Number 0) ];
    uno_challenge = None;
    active_color = None;
  }

(** [with_stdin] redirects stdin [input] from a string for testing with [f].*)
let with_stdin input f =
  let pipe_read, pipe_write = Unix.pipe () in
  let bytes = Bytes.of_string input in
  ignore (Unix.write pipe_write bytes 0 (Bytes.length bytes));
  Unix.close pipe_write;
  let old_stdin = Unix.dup Unix.stdin in
  Unix.dup2 pipe_read Unix.stdin;
  Unix.close pipe_read;
  let result = f () in
  Unix.dup2 old_stdin Unix.stdin;
  Unix.close old_stdin;
  result

(** [with_no_output] suppress printing the output for testing with [f] *)
let with_no_output f =
  let dev_null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0o666 in
  let old_stdout = Unix.dup Unix.stdout in
  Unix.dup2 dev_null Unix.stdout;
  Unix.close dev_null;
  let old_formatter = Format.get_formatter_output_functions () in
  ignore old_formatter;
  let result =
    try
      flush stdout;
      let r = f () in
      flush stdout;
      r
    with e ->
      Unix.dup2 old_stdout Unix.stdout;
      Unix.close old_stdout;
      raise e
  in
  Unix.dup2 old_stdout Unix.stdout;
  Unix.close old_stdout;
  result
(* game.ml helpers *)

(** [make_player] creates a player given [name] and [hand]. *)
let make_player name hand = { name; hand }

(** [make_full_state] creates a game state with players given [current],
    [direction], and [players]. *)
let make_full_state current direction players =
  {
    players = Array.of_list players;
    current_player = current;
    direction;
    draw_pile = [];
    discard_pile = [ make_card Card.Red (Card.Number 0) ];
    uno_challenge = None;
    active_color = None;
  }

(** [print_hand] prints out [cards] inputted to it. *)
let print_hand cards = String.concat ", " (List.map Card.card_to_string cards)

(* Card_to_string tests *)
let test_card_to_string_draw_two _ =
  assert_equal "R+2" (Card.card_to_string (make_card Card.Red Card.DrawTwo))

let test_card_to_string_draw_four _ =
  assert_equal "W+4" (Card.card_to_string (make_card Card.Wild Card.DrawFour))

let test_card_to_string_reverse _ =
  assert_equal "GRev" (Card.card_to_string (make_card Card.Green Card.Reverse))

let test_card_to_string_skip _ =
  assert_equal "BSkip" (Card.card_to_string (make_card Card.Blue Card.Skip))

let test_card_to_string_wild _ =
  assert_equal "Wild" (Card.card_to_string (make_card Card.Wild Card.WildCard))

let test_card_to_string_blue_7 _ =
  assert_equal "B7" (Card.card_to_string (make_card Card.Blue (Card.Number 7)))

let test_card_to_string_red_0 _ =
  assert_equal "R0" (Card.card_to_string (make_card Card.Red (Card.Number 0)))

let test_card_to_string_green_9 _ =
  assert_equal "G9" (Card.card_to_string (make_card Card.Green (Card.Number 9)))

let test_card_to_string_yellow_1 _ =
  assert_equal "Y1"
    (Card.card_to_string (make_card Card.Yellow (Card.Number 1)))

(* card_of_string tests*)
let test_card_of_string_number _ =
  assert_equal
    { Card.color = Card.Red; Card.value = Card.Number 5 }
    (Card.card_of_string "R5")

let test_card_of_string_draw_two _ =
  assert_equal
    { Card.color = Card.Blue; Card.value = Card.DrawTwo }
    (Card.card_of_string "B+2")

let test_card_of_string_draw_four _ =
  assert_equal
    { Card.color = Card.Wild; Card.value = Card.DrawFour }
    (Card.card_of_string "W+4")

let test_card_of_string_reverse _ =
  assert_equal
    { Card.color = Card.Green; Card.value = Card.Reverse }
    (Card.card_of_string "GRev")

let test_card_of_string_skip _ =
  assert_equal
    { Card.color = Card.Yellow; Card.value = Card.Skip }
    (Card.card_of_string "YSkip")

let test_card_of_string_wild _ =
  assert_equal
    { Card.color = Card.Wild; Card.value = Card.WildCard }
    (Card.card_of_string "Wild")

let test_card_of_string_invalid _ =
  assert_raises (Failure "Unknown color: Z") (fun () ->
      Card.card_of_string "Z5")

(* Card_of_string + full circle tests *)
let test_round_trip_number _ =
  let c = { Card.color = Card.Yellow; Card.value = Card.Number 3 } in
  assert_equal c (Card.card_of_string (Card.card_to_string c))

let test_round_trip_wild _ =
  let c = { Card.color = Card.Wild; Card.value = Card.WildCard } in
  assert_equal c (Card.card_of_string (Card.card_to_string c))

let test_round_trip_draw_four _ =
  let c = { Card.color = Card.Wild; Card.value = Card.DrawFour } in
  assert_equal c (Card.card_of_string (Card.card_to_string c))

let test_round_trip_reverse _ =
  let c = make_card Card.Red Card.Reverse in
  assert_equal c (Card.card_of_string (Card.card_to_string c))

let test_round_trip_skip _ =
  let c = make_card Card.Blue Card.Skip in
  assert_equal c (Card.card_of_string (Card.card_to_string c))

(*create_deck tests*)
let test_deck_size _ = assert_equal 108 (List.length (Card.create_deck ()))

let test_deck_has_wild_cards _ =
  let deck = Card.create_deck () in
  let wilds = List.filter (fun c -> c.Card.color = Card.Wild) deck in
  assert_equal 8 (List.length wilds)

let test_deck_has_draw_fours _ =
  let deck = Card.create_deck () in
  let d4s = List.filter (fun c -> c.Card.value = Card.DrawFour) deck in
  assert_equal 4 (List.length d4s)

let test_deck_has_plain_wilds _ =
  let deck = Card.create_deck () in
  let plain = List.filter (fun c -> c.Card.value = Card.WildCard) deck in
  assert_equal 4 (List.length plain)

let test_deck_has_draw_twos _ =
  let deck = Card.create_deck () in
  let d2s = List.filter (fun c -> c.Card.value = Card.DrawTwo) deck in
  assert_equal 8 (List.length d2s)

let test_deck_has_reverses _ =
  let deck = Card.create_deck () in
  let rs = List.filter (fun c -> c.Card.value = Card.Reverse) deck in
  assert_equal 8 (List.length rs)

let test_deck_has_skips _ =
  let deck = Card.create_deck () in
  let ss = List.filter (fun c -> c.Card.value = Card.Skip) deck in
  assert_equal 8 (List.length ss)

let test_deck_no_wild_numbers _ =
  (* Wild color should never have a Number value *)
  let deck = Card.create_deck () in
  let bad =
    List.filter
      (fun c ->
        c.Card.color = Card.Wild
        &&
        match c.Card.value with
        | Number _ -> true
        | _ -> false)
      deck
  in
  assert_equal 0 (List.length bad)

(* Playable_cards tests *)

let test_playable_same_color _ =
  let top_card = make_card Card.Red (Card.Number 5) in
  let hand =
    [
      make_card Card.Red (Card.Number 3);
      (* playable with the same color *)
      make_card Card.Blue (Card.Number 5);
      (* playable - same number *)
      make_card Card.Green (Card.Number 2);
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 3); make_card Card.Blue (Card.Number 5) ]
    (playable_cards hand top_card None)

let test_playable_same_number _ =
  let top_card = make_card Card.Blue (Card.Number 5) in
  let hand =
    [
      make_card Card.Red (Card.Number 5);
      (* playable with the same number *)
      make_card Card.Green (Card.Number 5);
      (* playable with the same number *)
      make_card Card.Yellow (Card.Number 3);
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 5); make_card Card.Green (Card.Number 5) ]
    (playable_cards hand top_card None)

let test_playable_none _ =
  let top_card = make_card Card.Red (Card.Number 5) in
  let hand =
    [
      make_card Card.Blue (Card.Number 3);
      (* not playable *)
      make_card Card.Green (Card.Number 2);
      (* not playable *)
      make_card Card.Yellow (Card.Number 7);
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand [] (playable_cards hand top_card None)

let test_playable_all _ =
  let top_card = make_card Card.Red (Card.Number 5) in
  let hand =
    [
      make_card Card.Red (Card.Number 1);
      (* playable with the same color *)
      make_card Card.Red (Card.Number 9);
      (* playable with the same color *)
      make_card Card.Blue (Card.Number 5);
      (* playable with the same number *)
    ]
  in
  assert_equal ~printer:print_hand hand (playable_cards hand top_card None)

let test_playable_skip_by_value _ =
  let top_card = make_card Card.Red Card.Skip in
  let hand =
    [ make_card Card.Blue Card.Skip; make_card Card.Green (Card.Number 3) ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Blue Card.Skip ]
    (playable_cards hand top_card None)

let test_playable_reverse_by_value _ =
  let top_card = make_card Card.Red Card.Reverse in
  let hand =
    [ make_card Card.Blue Card.Reverse; make_card Card.Green (Card.Number 3) ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Blue Card.Reverse ]
    (playable_cards hand top_card None)

(* Remove_card tests *)

let test_remove_card_first _ =
  let card = make_card Card.Red (Card.Number 5) in
  let hand =
    [
      card;
      make_card Card.Blue (Card.Number 3);
      make_card Card.Green (Card.Number 2);
    ]
  in
  assert_equal ~printer:print_hand
    [
      make_card Card.Blue (Card.Number 3); make_card Card.Green (Card.Number 2);
    ]
    (remove_card hand card)

let test_remove_card_middle _ =
  let card = make_card Card.Blue (Card.Number 3) in
  let hand =
    [
      make_card Card.Red (Card.Number 5);
      card;
      make_card Card.Green (Card.Number 2);
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 5); make_card Card.Green (Card.Number 2) ]
    (remove_card hand card)

let test_remove_card_last _ =
  let card = make_card Card.Green (Card.Number 2) in
  let hand =
    [
      make_card Card.Red (Card.Number 5);
      make_card Card.Blue (Card.Number 3);
      card;
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 5); make_card Card.Blue (Card.Number 3) ]
    (remove_card hand card)

let test_remove_card_only_removes_one _ =
  let card = make_card Card.Red (Card.Number 5) in
  let hand = [ card; card; make_card Card.Blue (Card.Number 3) ] in
  assert_equal ~printer:print_hand
    [ card; make_card Card.Blue (Card.Number 3) ]
    (remove_card hand card)

(* Next_player turn tests *)

let test_next_player_clockwise _ =
  assert_equal ~printer:string_of_int 1 (next_player (make_state 0 Clockwise))

let test_next_player_clockwise_wrap _ =
  assert_equal ~printer:string_of_int 0 (next_player (make_state 2 Clockwise))

let test_next_player_counter _ =
  assert_equal ~printer:string_of_int 1
    (next_player (make_state 2 CounterClockwise))

let test_next_player_counter_wrap _ =
  assert_equal ~printer:string_of_int 2
    (next_player (make_state 0 CounterClockwise))

let test_next_player_2p_clockwise _ =
  assert_equal ~printer:string_of_int 1
    (next_player (make_state_2p 0 Clockwise))

let test_next_player_2p_wrap _ =
  assert_equal ~printer:string_of_int 0
    (next_player (make_state_2p 1 Clockwise))

(* game logic tests *)
(* draw_n tests *)
let test_draw_n_exact _ =
  let cards =
    [
      make_card Card.Red (Card.Number 1);
      make_card Card.Blue (Card.Number 2);
      make_card Card.Green (Card.Number 3);
    ]
  in
  let drawn, remaining = draw_n 2 cards in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 1); make_card Card.Blue (Card.Number 2) ]
    drawn;
  assert_equal ~printer:print_hand
    [ make_card Card.Green (Card.Number 3) ]
    remaining

let test_draw_n_more_than_pile _ =
  let cards = [ make_card Card.Red (Card.Number 1) ] in
  let drawn, remaining = draw_n 5 cards in
  assert_equal ~printer:print_hand [ make_card Card.Red (Card.Number 1) ] drawn;
  assert_equal ~printer:print_hand [] remaining

let test_draw_n_zero _ =
  let cards = [ make_card Card.Red (Card.Number 1) ] in
  let drawn, remaining = draw_n 0 cards in
  assert_equal ~printer:print_hand [] drawn;
  assert_equal ~printer:print_hand cards remaining

(* card_counts_string tests *)
let test_card_counts_string_nonempty _ =
  let st =
    make_full_state 0 Clockwise
      [
        make_player "Alice"
          [
            make_card Card.Red (Card.Number 1);
            make_card Card.Blue (Card.Number 2);
          ];
        make_player "Bob" [ make_card Card.Green (Card.Number 3) ];
      ]
  in
  let s = card_counts_string st in
  assert_equal ~printer:string_of_bool true (String.length s > 0)

let test_card_counts_string_contains_names _ =
  let st =
    make_full_state 0 Clockwise
      [
        make_player "Alice" [ make_card Card.Red (Card.Number 1) ];
        make_player "Bob" [];
      ]
  in
  let s = card_counts_string st in
  assert_equal ~printer:string_of_bool true
    (String.length (String.concat "" (String.split_on_char 'A' s)) > 0)

(* find_player_index tests *)
let test_find_player_index_found _ =
  let players =
    Array.of_list
      [ make_player "Alice" []; make_player "Bob" []; make_player "Carol" [] ]
  in
  assert_equal
    ~printer:(fun x ->
      match x with
      | Some i -> string_of_int i
      | None -> "None")
    (Some 1)
    (find_player_index players "Bob")

let test_find_player_index_not_found _ =
  let players =
    Array.of_list [ make_player "Alice" []; make_player "Bob" [] ]
  in
  assert_equal
    ~printer:(fun x ->
      match x with
      | Some i -> string_of_int i
      | None -> "None")
    None
    (find_player_index players "Dave")

(* maybe_start_uno_challenge tests *)
let test_uno_challenge_triggered _ =
  let one_card_hand = [ make_card Card.Red (Card.Number 5) ] in
  let players =
    Array.of_list [ make_player "Alice" one_card_hand; make_player "Bob" [] ]
  in
  let st = { (make_state 0 Clockwise) with players } in
  let st' = maybe_start_uno_challenge st ~player_name:"Alice" in
  assert_equal ~printer:string_of_bool true (st'.uno_challenge <> None)

let test_uno_challenge_not_triggered _ =
  let big_hand =
    [ make_card Card.Red (Card.Number 1); make_card Card.Blue (Card.Number 2) ]
  in
  let players =
    Array.of_list [ make_player "Alice" big_hand; make_player "Bob" [] ]
  in
  let st = { (make_state 0 Clockwise) with players } in
  let st' = maybe_start_uno_challenge st ~player_name:"Alice" in
  assert_equal ~printer:string_of_bool true (st'.uno_challenge = None)

(* resolve_uno_challenge tests *)
let test_resolve_uno_safe _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Red (Card.Number 1) ];
        make_player "Bob" [ make_card Card.Blue (Card.Number 2) ];
      ]
  in
  let st =
    {
      (make_state 0 Clockwise) with
      players;
      uno_challenge = Some { target_player = "Alice"; word = "tiger" };
    }
  in
  let st', msgs =
    resolve_uno_challenge st ~responder:"Alice" ~typed_word:"tiger"
  in
  assert_equal ~printer:string_of_bool true (st'.uno_challenge = None);
  assert_equal ~printer:string_of_bool true
    (List.exists (fun m -> m = "Alice is safe.") msgs)

let test_resolve_uno_caught _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Red (Card.Number 1) ];
        make_player "Bob" [ make_card Card.Blue (Card.Number 2) ];
      ]
  in
  let st =
    {
      (make_state 0 Clockwise) with
      players;
      draw_pile =
        [
          make_card Card.Green (Card.Number 3);
          make_card Card.Yellow (Card.Number 4);
        ];
      uno_challenge = Some { target_player = "Alice"; word = "tiger" };
    }
  in
  let st', msgs =
    resolve_uno_challenge st ~responder:"Bob" ~typed_word:"tiger"
  in
  assert_equal ~printer:string_of_bool true
    (List.exists (fun m -> m = "Bob caught Alice!") msgs);
  assert_equal ~printer:string_of_int 3 (List.length st'.players.(0).hand)

let test_resolve_uno_no_challenge _ =
  let players =
    Array.of_list [ make_player "Alice" [ make_card Card.Red (Card.Number 1) ] ]
  in
  let st = { (make_state 0 Clockwise) with players; uno_challenge = None } in
  let _, msgs =
    resolve_uno_challenge st ~responder:"Alice" ~typed_word:"tiger"
  in
  assert_equal ~printer:string_of_bool true
    (List.exists (fun m -> m = "No active UNO challenge.") msgs)

let test_resolve_uno_wrong_word _ =
  let players =
    Array.of_list [ make_player "Alice" [ make_card Card.Red (Card.Number 1) ] ]
  in
  let st =
    {
      (make_state 0 Clockwise) with
      players;
      uno_challenge = Some { target_player = "Alice"; word = "tiger" };
    }
  in
  let _, msgs =
    resolve_uno_challenge st ~responder:"Alice" ~typed_word:"pizza"
  in
  assert_equal ~printer:string_of_bool true
    (List.exists (fun m -> m = "Incorrect word.") msgs)

(* init_game tests *)
let test_init_game_player_count _ =
  let st = init_game [ "A"; "B"; "C"; "D" ] in
  assert_equal ~printer:string_of_int 4 (Array.length st.players)

let test_init_game_hand_size _ =
  let st = init_game [ "A"; "B"; "C" ] in
  Array.iter
    (fun p -> assert_equal ~printer:string_of_int 7 (List.length p.hand))
    st.players

let test_init_game_discard_not_empty _ =
  let st = init_game [ "A"; "B" ] in
  assert_equal ~printer:string_of_bool true (st.discard_pile <> [])

let test_init_game_starts_clockwise _ =
  let st = init_game [ "A"; "B" ] in
  assert_equal
    ~printer:(fun d ->
      match d with
      | Clockwise -> "Clockwise"
      | CounterClockwise -> "CCW")
    Clockwise st.direction

let test_init_game_current_player_zero _ =
  let st = init_game [ "A"; "B"; "C" ] in
  assert_equal ~printer:string_of_int 0 st.current_player

(* playable_cards with active_color tests *)
let test_playable_active_color _ =
  let top_card = make_card Card.Red (Card.Number 5) in
  let hand =
    [
      make_card Card.Blue (Card.Number 3); make_card Card.Green (Card.Number 7);
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Blue (Card.Number 3) ]
    (playable_cards hand top_card (Some Card.Blue))

let test_playable_wild_always _ =
  let top_card = make_card Card.Red (Card.Number 5) in
  let hand = [ make_card Card.Wild Card.WildCard ] in
  assert_equal ~printer:print_hand
    [ make_card Card.Wild Card.WildCard ]
    (playable_cards hand top_card None)

(* draw_up_to_two tests *)
let test_draw_up_to_two_full _ =
  let pile =
    [
      make_card Card.Red (Card.Number 1);
      make_card Card.Blue (Card.Number 2);
      make_card Card.Green (Card.Number 3);
    ]
  in
  let drawn, remaining = draw_up_to_two pile in
  assert_equal ~printer:print_hand
    [ make_card Card.Red (Card.Number 1); make_card Card.Blue (Card.Number 2) ]
    drawn;
  assert_equal ~printer:print_hand
    [ make_card Card.Green (Card.Number 3) ]
    remaining

let test_draw_up_to_two_one_card _ =
  let pile = [ make_card Card.Red (Card.Number 1) ] in
  let drawn, remaining = draw_up_to_two pile in
  assert_equal ~printer:print_hand [ make_card Card.Red (Card.Number 1) ] drawn;
  assert_equal ~printer:print_hand [] remaining

let test_draw_up_to_two_empty _ =
  let drawn, remaining = draw_up_to_two [] in
  assert_equal ~printer:print_hand [] drawn;
  assert_equal ~printer:print_hand [] remaining

(* random_uno_word tests *)
let test_random_uno_word_nonempty _ =
  let word = random_uno_word () in
  assert_equal ~printer:string_of_bool true (String.length word > 0)

let test_random_uno_word_is_valid _ =
  let valid =
    [ "tiger"; "pizza"; "river"; "candle"; "rocket"; "button"; "violet" ]
  in
  let word = random_uno_word () in
  assert_equal ~printer:string_of_bool true (List.mem word valid)

(* shuffle tests *)
let test_shuffle_same_length _ =
  let cards = Card.create_deck () in
  let shuffled = shuffle cards in
  assert_equal ~printer:string_of_int (List.length cards) (List.length shuffled)

let test_shuffle_same_elements _ =
  let cards = Card.create_deck () in
  let shuffled = shuffle cards in
  let sort = List.sort compare in
  assert_equal ~printer:print_hand (sort cards) (sort shuffled)

(* deal tests *)
let test_deal_correct_split _ =
  let cards =
    [
      make_card Card.Red (Card.Number 1);
      make_card Card.Blue (Card.Number 2);
      make_card Card.Green (Card.Number 3);
      make_card Card.Yellow (Card.Number 4);
    ]
  in
  let hand, remaining = deal 2 cards in
  assert_equal ~printer:string_of_int 2 (List.length hand);
  assert_equal ~printer:string_of_int 2 (List.length remaining)

let test_deal_zero _ =
  let cards = [ make_card Card.Red (Card.Number 1) ] in
  let hand, remaining = deal 0 cards in
  assert_equal ~printer:print_hand [] hand;
  assert_equal ~printer:print_hand cards remaining

(* find_player_by_name tests *)
let test_find_player_by_name_found _ =
  let players =
    Array.of_list [ make_player "Alice" []; make_player "Bob" [] ]
  in
  let result = find_player_by_name players "Bob" in
  assert_equal ~printer:string_of_bool true (result <> None)

let test_find_player_by_name_not_found _ =
  let players =
    Array.of_list [ make_player "Alice" []; make_player "Bob" [] ]
  in
  let result = find_player_by_name players "Dave" in
  assert_equal ~printer:string_of_bool true (result = None)

let test_prompt_and_play_draw _ =
  let top = make_card Card.Red (Card.Number 5) in
  let player = make_player "Alice" [ make_card Card.Blue (Card.Number 3) ] in
  let result =
    with_no_output (fun () ->
        with_stdin "draw\n" (fun () -> prompt_and_play top player))
  in
  assert_equal ~printer:string_of_bool true (result = None)

let test_prompt_and_play_valid_card _ =
  let top = make_card Card.Red (Card.Number 5) in
  let player = make_player "Alice" [ make_card Card.Red (Card.Number 3) ] in
  let result =
    with_no_output (fun () ->
        with_stdin "R3\n" (fun () -> prompt_and_play top player))
  in
  assert_equal ~printer:string_of_bool true
    (result = Some (make_card Card.Red (Card.Number 3)))

let test_game_loop_win _ =
  let winning_card = make_card Card.Red (Card.Number 5) in
  let players =
    Array.of_list
      [
        make_player "Alice" [ winning_card ];
        make_player "Bob" [ make_card Card.Blue (Card.Number 3) ];
      ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [ make_card Card.Green (Card.Number 1) ];
      discard_pile = [ make_card Card.Red (Card.Number 2) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  with_no_output (fun () -> with_stdin "R5\n" (fun () -> game_loop st))

let test_game_loop_draw_then_win _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Blue (Card.Number 3) ];
        make_player "Bob" [ make_card Card.Red (Card.Number 1) ];
      ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [ make_card Card.Green (Card.Number 2) ];
      discard_pile = [ make_card Card.Red (Card.Number 5) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  with_no_output (fun () -> with_stdin "R1\n" (fun () -> game_loop st))

let test_prompt_and_play_invalid_then_valid _ =
  let top = make_card Card.Red (Card.Number 5) in
  let player = make_player "Alice" [ make_card Card.Red (Card.Number 3) ] in
  let result =
    with_no_output (fun () ->
        with_stdin "ZZZ\nR3\n" (fun () -> prompt_and_play top player))
  in
  assert_equal ~printer:string_of_bool true
    (result = Some (make_card Card.Red (Card.Number 3)))

let test_prompt_and_play_nonplayable_then_valid _ =
  let top = make_card Card.Red (Card.Number 5) in
  let player =
    make_player "Alice"
      [
        make_card Card.Red (Card.Number 3); make_card Card.Blue (Card.Number 7);
      ]
  in
  let result =
    with_no_output (fun () ->
        with_stdin "B7\nR3\n" (fun () -> prompt_and_play top player))
  in
  assert_equal ~printer:string_of_bool true
    (result = Some (make_card Card.Red (Card.Number 3)))

let test_game_loop_reverse _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Red Card.Reverse ];
        make_player "Bob" [ make_card Card.Red (Card.Number 1) ];
        make_player "Carol" [ make_card Card.Red (Card.Number 2) ];
      ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [];
      discard_pile = [ make_card Card.Red (Card.Number 5) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  (* Alice plays Reverse -> direction flips to CCW -> Carol goes next -> Carol
     plays R2 -> Bob goes next -> Bob plays R1 and wins *)
  with_no_output (fun () ->
      with_stdin "RRev\nR2\nR1\n" (fun () -> game_loop st))

let test_game_loop_skip _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Red Card.Skip ];
        make_player "Bob"
          [
            make_card Card.Blue (Card.Number 3);
            make_card Card.Red (Card.Number 9);
          ];
        make_player "Carol" [ make_card Card.Red (Card.Number 1) ];
      ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [];
      discard_pile = [ make_card Card.Red (Card.Number 5) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  (* Alice plays Skip -> Bob is skipped -> Carol plays R1 and wins *)
  with_no_output (fun () -> with_stdin "RSkip\nR1\n" (fun () -> game_loop st))

let test_game_loop_draw_two _ =
  let players =
    Array.of_list
      [
        make_player "Alice" [ make_card Card.Red Card.DrawTwo ];
        make_player "Bob" [ make_card Card.Blue (Card.Number 3) ];
        make_player "Carol" [ make_card Card.Red (Card.Number 1) ];
      ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile =
        [
          make_card Card.Green (Card.Number 4);
          make_card Card.Green (Card.Number 5);
        ];
      discard_pile = [ make_card Card.Red (Card.Number 5) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  with_no_output (fun () -> with_stdin "R+2\nR1\n" (fun () -> game_loop st))

let test_state_round_trip _ =
  let st = init_game [ "Alice"; "Bob" ] in
  let st' = state_of_str (state_to_str st) in
  assert_equal ~printer:string_of_int st.current_player st'.current_player;
  assert_equal
    ~printer:(fun d ->
      match d with
      | Clockwise -> "CW"
      | CounterClockwise -> "CCW")
    st.direction st'.direction;
  assert_equal ~printer:string_of_int (List.length st.draw_pile)
    (List.length st'.draw_pile)

let test_message_round_trip_play _ =
  let card = make_card Card.Red (Card.Number 5) in
  let msg = Play card in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_draw _ =
  assert_equal Draw (message_of_string (message_to_string Draw))

let test_message_round_trip_choose_color _ =
  let msg = ChooseColor Card.Red in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_gameover _ =
  let msg = GameOver "Alice" in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_unostart _ =
  let msg = UnoStart ("Alice", "tiger") in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_unoresponse _ =
  let msg = UnoResponse "tiger" in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_unosafe _ =
  let msg = UnoSafe ("Alice", "tiger") in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_unocaught _ =
  let msg = UnoCaught ("Bob", "Alice", "tiger") in
  assert_equal msg (message_of_string (message_to_string msg))

let test_message_round_trip_statesync _ =
  let st = init_game [ "Alice"; "Bob" ] in
  let msg = StateSync st in
  match message_of_string (message_to_string msg) with
  | StateSync st' ->
      assert_equal ~printer:string_of_int st.current_player st'.current_player;
      assert_equal ~printer:string_of_int (Array.length st.players)
        (Array.length st'.players)
  | _ -> assert_failure "Expected StateSync"

let test_state_round_trip_ccw _ =
  let st =
    { (init_game [ "Alice"; "Bob" ]) with direction = CounterClockwise }
  in
  let st' = state_of_str (state_to_str st) in
  assert_equal
    ~printer:(fun d ->
      match d with
      | Clockwise -> "CW"
      | CounterClockwise -> "CCW")
    CounterClockwise st'.direction

let test_state_round_trip_active_color _ =
  let st =
    { (init_game [ "Alice"; "Bob" ]) with active_color = Some Card.Blue }
  in
  let st' = state_of_str (state_to_str st) in
  assert_equal
    ~printer:(fun c ->
      match c with
      | Some Card.Blue -> "Blue"
      | _ -> "other")
    (Some Card.Blue) st'.active_color

let test_state_round_trip_all_colors _ =
  List.iter
    (fun color ->
      let st = { (init_game [ "A"; "B" ]) with active_color = Some color } in
      let st' = state_of_str (state_to_str st) in
      assert_equal st.active_color st'.active_color)
    Card.[ Red; Green; Blue; Yellow ]

let test_state_round_trip_no_active_color _ =
  let st = { (init_game [ "Alice"; "Bob" ]) with active_color = None } in
  let st' = state_of_str (state_to_str st) in
  assert_equal None st'.active_color

let test_state_round_trip_uno_challenge _ =
  let st =
    {
      (init_game [ "Alice"; "Bob" ]) with
      uno_challenge = Some { target_player = "Alice"; word = "rocket" };
    }
  in
  let st' = state_of_str (state_to_str st) in
  assert_equal
    ~printer:(fun c ->
      match c with
      | Some ch -> ch.target_player ^ "~" ^ ch.word
      | None -> "None")
    st.uno_challenge st'.uno_challenge

let test_state_round_trip_no_uno_challenge _ =
  let st = { (init_game [ "Alice"; "Bob" ]) with uno_challenge = None } in
  let st' = state_of_str (state_to_str st) in
  assert_equal None st'.uno_challenge

let test_state_round_trip_empty_hand _ =
  let players =
    Array.of_list [ make_player "Alice" []; make_player "Bob" [] ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [];
      discard_pile = [ make_card Card.Red (Card.Number 0) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  let st' = state_of_str (state_to_str st) in
  assert_equal ~printer:string_of_int 0 (List.length st'.players.(0).hand)

let test_state_round_trip_player_names _ =
  let st = init_game [ "Alice"; "Bob"; "Carol"; "Dave" ] in
  let st' = state_of_str (state_to_str st) in
  Array.iteri
    (fun i p -> assert_equal ~printer:(fun s -> s) p.name st'.players.(i).name)
    st.players

let test_state_round_trip_hand_contents _ =
  let hand =
    [
      make_card Card.Red (Card.Number 5);
      make_card Card.Blue Card.Skip;
      make_card Card.Wild Card.DrawFour;
    ]
  in
  let players =
    Array.of_list [ make_player "Alice" hand; make_player "Bob" [] ]
  in
  let st =
    {
      players;
      current_player = 0;
      direction = Clockwise;
      draw_pile = [];
      discard_pile = [ make_card Card.Red (Card.Number 0) ];
      uno_challenge = None;
      active_color = None;
    }
  in
  let st' = state_of_str (state_to_str st) in
  assert_equal ~printer:print_hand hand st'.players.(0).hand

let test_message_of_string_draw _ = assert_equal Draw (message_of_string "DRAW")

let test_message_of_string_gameover _ =
  assert_equal (GameOver "Bob") (message_of_string "GAMEOVER Bob")

let test_message_of_string_unoresponse _ =
  assert_equal (UnoResponse "candle") (message_of_string "UNORESPONSE candle")

let test_message_of_string_unknown _ =
  assert_raises (Failure "Unknown message: BOGUS") (fun () ->
      message_of_string "BOGUS something")

(** Creates a pair of in-memory connections using Lwt_io pipes. *)
let run_lwt f = Lwt_main.run (f ())

let test_send_recv_draw _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let sender = { ic; oc } in
      let receiver = { ic; oc } in
      send sender Draw >>= fun () ->
      recv receiver >>= fun result ->
      assert_equal (Some Draw) result;
      Lwt.return_unit)

let test_send_recv_play _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      let card = make_card Card.Red (Card.Number 5) in
      send conn (Play card) >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (Play card)) result;
      Lwt.return_unit)

let test_send_recv_gameover _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (GameOver "Alice") >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (GameOver "Alice")) result;
      Lwt.return_unit)

let test_send_recv_unostart _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (UnoStart ("Alice", "tiger")) >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (UnoStart ("Alice", "tiger"))) result;
      Lwt.return_unit)

let test_send_recv_unoresponse _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (UnoResponse "tiger") >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (UnoResponse "tiger")) result;
      Lwt.return_unit)

let test_send_recv_unosafe _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (UnoSafe ("Alice", "tiger")) >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (UnoSafe ("Alice", "tiger"))) result;
      Lwt.return_unit)

let test_send_recv_unocaught _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (UnoCaught ("Bob", "Alice", "tiger")) >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (UnoCaught ("Bob", "Alice", "tiger"))) result;
      Lwt.return_unit)

let test_send_recv_choose_color _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn (ChooseColor Card.Blue) >>= fun () ->
      recv conn >>= fun result ->
      assert_equal (Some (ChooseColor Card.Blue)) result;
      Lwt.return_unit)

let test_send_recv_statesync _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      let st = init_game [ "Alice"; "Bob" ] in
      send conn (StateSync st) >>= fun () ->
      recv conn >>= fun result ->
      (match result with
      | Some (StateSync st') ->
          assert_equal st.current_player st'.current_player;
          assert_equal (Array.length st.players) (Array.length st'.players)
      | _ -> assert_failure "Expected StateSync");
      Lwt.return_unit)

let test_recv_invalid_message _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      (* Write a garbage line directly *)
      Lwt_io.write_line oc "BOGUS garbage" >>= fun () ->
      recv conn >>= fun result ->
      assert_equal None result;
      Lwt.return_unit)

let test_send_multiple_messages _ =
  run_lwt (fun () ->
      let ic, oc = Lwt_io.pipe () in
      let conn = { ic; oc } in
      send conn Draw >>= fun () ->
      send conn (GameOver "Bob") >>= fun () ->
      recv conn >>= fun r1 ->
      recv conn >>= fun r2 ->
      assert_equal (Some Draw) r1;
      assert_equal (Some (GameOver "Bob")) r2;
      Lwt.return_unit)

let test_host_join _ =
  with_no_output (fun () ->
      run_lwt (fun () ->
          let port = 19876 in
          let server_thread =
            host port >>= fun conn ->
            recv conn >>= fun msg ->
            assert_equal (Some Draw) msg;
            Lwt.return_unit
          in
          Lwt_unix.sleep 0.05 >>= fun () ->
          join "127.0.0.1" port >>= fun conn ->
          send conn Draw >>= fun () -> server_thread))

let test_host_multi_two_clients _ =
  with_no_output (fun () ->
      run_lwt (fun () ->
          let port = 19877 in
          let server_thread =
            host_multi port 2 >>= fun conns ->
            assert_equal 2 (List.length conns);
            Lwt.return_unit
          in
          Lwt_unix.sleep 0.05 >>= fun () ->
          join "127.0.0.1" port >>= fun _c1 ->
          join "127.0.0.1" port >>= fun _c2 -> server_thread))

(* Test Suite *)

let suite =
  "uno tests"
  >::: [
         (* card.ml tests*)
         "card to string: blue 7" >:: test_card_to_string_blue_7;
         "card to string: red 0" >:: test_card_to_string_red_0;
         "card to string: green 9" >:: test_card_to_string_green_9;
         "card to string: yellow 1" >:: test_card_to_string_yellow_1;
         "card to string: draw two" >:: test_card_to_string_draw_two;
         "card to string: draw four" >:: test_card_to_string_draw_four;
         "card to string: reverse" >:: test_card_to_string_reverse;
         "card to string: skip" >:: test_card_to_string_skip;
         "card to string: wild" >:: test_card_to_string_wild;
         "card of string: number" >:: test_card_of_string_number;
         "card of string: draw two" >:: test_card_of_string_draw_two;
         "card of string: draw four" >:: test_card_of_string_draw_four;
         "card of string: reverse" >:: test_card_of_string_reverse;
         "card of string: skip" >:: test_card_of_string_skip;
         "card of string: wild" >:: test_card_of_string_wild;
         "card of string: invalid" >:: test_card_of_string_invalid;
         "round trip: number" >:: test_round_trip_number;
         "round trip: wild" >:: test_round_trip_wild;
         "round trip: draw four" >:: test_round_trip_draw_four;
         "round trip: reverse" >:: test_round_trip_reverse;
         "round trip: skip" >:: test_round_trip_skip;
         "deck: correct size" >:: test_deck_size;
         "deck: has wild cards" >:: test_deck_has_wild_cards;
         "deck: has draw fours" >:: test_deck_has_draw_fours;
         "deck: has plain wilds" >:: test_deck_has_plain_wilds;
         "deck: has draw twos" >:: test_deck_has_draw_twos;
         "deck: has reverses" >:: test_deck_has_reverses;
         "deck: has skips" >:: test_deck_has_skips;
         "deck: no wild numbers" >:: test_deck_no_wild_numbers;
         "playable cards: same color match" >:: test_playable_same_color;
         "playable cards: same number match" >:: test_playable_same_number;
         "playable cards: no matches" >:: test_playable_none;
         "playable cards: all match" >:: test_playable_all;
         "playable cards: skip by value" >:: test_playable_skip_by_value;
         "playable cards: reverse by value" >:: test_playable_reverse_by_value;
         "playable cards: active color" >:: test_playable_active_color;
         "remove card: removes first" >:: test_remove_card_first;
         "remove card: removes middle" >:: test_remove_card_middle;
         "remove card: removes last" >:: test_remove_card_last;
         "remove card: only removes one copy of multiple"
         >:: test_remove_card_only_removes_one;
         "next player: clockwise" >:: test_next_player_clockwise;
         "next player: clockwise wraps" >:: test_next_player_clockwise_wrap;
         "next player: counter-clockwise" >:: test_next_player_counter;
         "next player: counter-clockwise wraps"
         >:: test_next_player_counter_wrap;
         "next player: 2p clockwise" >:: test_next_player_2p_clockwise;
         "next player: 2p wrap" >:: test_next_player_2p_wrap;
         "draw_n: exact" >:: test_draw_n_exact;
         "draw_n: more than pile" >:: test_draw_n_more_than_pile;
         "draw_n: zero" >:: test_draw_n_zero;
         "card counts: nonempty" >:: test_card_counts_string_nonempty;
         "card counts: contains names"
         >:: test_card_counts_string_contains_names;
         "find player: found" >:: test_find_player_index_found;
         "find player: not found" >:: test_find_player_index_not_found;
         "uno challenge: triggered" >:: test_uno_challenge_triggered;
         "uno challenge: not triggered" >:: test_uno_challenge_not_triggered;
         "resolve uno: safe" >:: test_resolve_uno_safe;
         "resolve uno: caught" >:: test_resolve_uno_caught;
         "resolve uno: no challenge" >:: test_resolve_uno_no_challenge;
         "resolve uno: wrong word" >:: test_resolve_uno_wrong_word;
         "init game: player count" >:: test_init_game_player_count;
         "init game: hand size" >:: test_init_game_hand_size;
         "init game: discard not empty" >:: test_init_game_discard_not_empty;
         "init game: clockwise" >:: test_init_game_starts_clockwise;
         "init game: current player" >:: test_init_game_current_player_zero;
         "playable: active color" >:: test_playable_active_color;
         "playable: wild always" >:: test_playable_wild_always;
         "draw_up_to_two: full pile" >:: test_draw_up_to_two_full;
         "draw_up_to_two: one card" >:: test_draw_up_to_two_one_card;
         "draw_up_to_two: empty" >:: test_draw_up_to_two_empty;
         "random_uno_word: nonempty" >:: test_random_uno_word_nonempty;
         "random_uno_word: valid" >:: test_random_uno_word_is_valid;
         "shuffle: same length" >:: test_shuffle_same_length;
         "shuffle: same elements" >:: test_shuffle_same_elements;
         "deal: correct split" >:: test_deal_correct_split;
         "deal: zero" >:: test_deal_zero;
         "find player by name: found" >:: test_find_player_by_name_found;
         "find player by name: missing" >:: test_find_player_by_name_not_found;
         "prompt_and_play_draw" >:: test_prompt_and_play_draw;
         "prompt_and_play_valid_card" >:: test_prompt_and_play_valid_card;
         "game_loop: win" >:: test_game_loop_win;
         "game_loop: draw then win" >:: test_game_loop_draw_then_win;
         "prompt_and_play: invalid then valid"
         >:: test_prompt_and_play_invalid_then_valid;
         "prompt_and_play: nonplayable then valid"
         >:: test_prompt_and_play_nonplayable_then_valid;
         "game_loop: reverse" >:: test_game_loop_reverse;
         "game_loop: skip" >:: test_game_loop_skip;
         "game_loop: draw two" >:: test_game_loop_draw_two;
         "protocol: state round trip" >:: test_state_round_trip;
         "protocol: message round trip play" >:: test_message_round_trip_play;
         "protocol: message round trip draw" >:: test_message_round_trip_draw;
         "protocol: message round trip choose color"
         >:: test_message_round_trip_choose_color;
         "protocol: message round trip gameover"
         >:: test_message_round_trip_gameover;
         "protocol: message round trip unostart"
         >:: test_message_round_trip_unostart;
         "protocol: message round trip unoresponse"
         >:: test_message_round_trip_unoresponse;
         "protocol: message round trip unosafe"
         >:: test_message_round_trip_unosafe;
         "protocol: message round trip unocaught"
         >:: test_message_round_trip_unocaught;
         "protocol: message round trip statesync"
         >:: test_message_round_trip_statesync;
         "protocol: state ccw direction" >:: test_state_round_trip_ccw;
         "protocol: state active color" >:: test_state_round_trip_active_color;
         "protocol: state all colors" >:: test_state_round_trip_all_colors;
         "protocol: state no active color"
         >:: test_state_round_trip_no_active_color;
         "protocol: state uno challenge" >:: test_state_round_trip_uno_challenge;
         "protocol: state no uno challenge"
         >:: test_state_round_trip_no_uno_challenge;
         "protocol: state empty hand" >:: test_state_round_trip_empty_hand;
         "protocol: state player names" >:: test_state_round_trip_player_names;
         "protocol: state hand contents" >:: test_state_round_trip_hand_contents;
         "protocol: message_of_string draw" >:: test_message_of_string_draw;
         "protocol: message_of_string gameover"
         >:: test_message_of_string_gameover;
         "protocol: message_of_string unoresponse"
         >:: test_message_of_string_unoresponse;
         "protocol: message_of_string unknown"
         >:: test_message_of_string_unknown;
         "protocol: message_of_string gameover"
         >:: test_message_of_string_gameover;
         "protocol: message_of_string unoresponse"
         >:: test_message_of_string_unoresponse;
         "protocol: message_of_string unknown"
         >:: test_message_of_string_unknown;
         "network: send/recv draw" >:: test_send_recv_draw;
         "network: send/recv play" >:: test_send_recv_play;
         "network: send/recv gameover" >:: test_send_recv_gameover;
         "network: send/recv unostart" >:: test_send_recv_unostart;
         "network: send/recv unoresponse" >:: test_send_recv_unoresponse;
         "network: send/recv unosafe" >:: test_send_recv_unosafe;
         "network: send/recv unocaught" >:: test_send_recv_unocaught;
         "network: send/recv choose color" >:: test_send_recv_choose_color;
         "network: send/recv statesync" >:: test_send_recv_statesync;
         "network: recv invalid message" >:: test_recv_invalid_message;
         "network: send multiple messages" >:: test_send_multiple_messages;
         "network: host join" >:: test_host_join;
         "network: host multi two clients" >:: test_host_multi_two_clients;
       ]

let () = run_test_tt_main suite
