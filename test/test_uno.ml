open OUnit2
open Uno
open Game

(* Helper functions *)

(** [make_card] makes a card with [color] and [number]. It is a helper function.
*)
let make_card color number = { Card.color; Card.value = Card.Number number }

(** [make_state] makes a 3 player state with [current] player and [direction] *)
let make_state current direction =
  {
    players = Array.make 3 { name = "x"; hand = [] };
    current_player = current;
    direction;
    draw_pile = [];
    discard_pile = [ make_card Card.Red 0 ];
    uno_challenge = None;
    active_color = None;
  }

let print_hand cards = String.concat ", " (List.map Card.card_to_string cards)

(* Card_to_string tests *)

let test_card_to_string_blue_7 _ =
  assert_equal "B7" (Card.card_to_string (make_card Card.Blue 7))

let test_card_to_string_red_0 _ =
  assert_equal "R0" (Card.card_to_string (make_card Card.Red 0))

let test_card_to_string_green_9 _ =
  assert_equal "G9" (Card.card_to_string (make_card Card.Green 9))

let test_card_to_string_yellow_1 _ =
  assert_equal "Y1" (Card.card_to_string (make_card Card.Yellow 1))

(* Playable_cards tests *)

let test_playable_same_color _ =
  let top_card = make_card Card.Red 5 in
  let hand =
    [
      make_card Card.Red 3;
      (* playable with the same color *)
      make_card Card.Blue 5;
      (* playable - same number *)
      make_card Card.Green 2;
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red 3; make_card Card.Blue 5 ]
    (playable_cards hand top_card None)

let test_playable_same_number _ =
  let top_card = make_card Card.Blue 5 in
  let hand =
    [
      make_card Card.Red 5;
      (* playable with the same number *)
      make_card Card.Green 5;
      (* playable with the same number *)
      make_card Card.Yellow 3;
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand
    [ make_card Card.Red 5; make_card Card.Green 5 ]
    (playable_cards hand top_card None)

let test_playable_none _ =
  let top_card = make_card Card.Red 5 in
  let hand =
    [
      make_card Card.Blue 3;
      (* not playable *)
      make_card Card.Green 2;
      (* not playable *)
      make_card Card.Yellow 7;
      (* not playable *)
    ]
  in
  assert_equal ~printer:print_hand [] (playable_cards hand top_card None)

let test_playable_all _ =
  let top_card = make_card Card.Red 5 in
  let hand =
    [
      make_card Card.Red 1;
      (* playable with the same color *)
      make_card Card.Red 9;
      (* playable with the same color *)
      make_card Card.Blue 5;
      (* playable with the same number *)
    ]
  in
  assert_equal ~printer:print_hand hand (playable_cards hand top_card None)

(* Remove_card tests *)

let test_remove_card_first _ =
  let card = make_card Card.Red 5 in
  let hand = [ card; make_card Card.Blue 3; make_card Card.Green 2 ] in
  assert_equal ~printer:print_hand
    [ make_card Card.Blue 3; make_card Card.Green 2 ]
    (remove_card hand card)

let test_remove_card_middle _ =
  let card = make_card Card.Blue 3 in
  let hand = [ make_card Card.Red 5; card; make_card Card.Green 2 ] in
  assert_equal ~printer:print_hand
    [ make_card Card.Red 5; make_card Card.Green 2 ]
    (remove_card hand card)

let test_remove_card_last _ =
  let card = make_card Card.Green 2 in
  let hand = [ make_card Card.Red 5; make_card Card.Blue 3; card ] in
  assert_equal ~printer:print_hand
    [ make_card Card.Red 5; make_card Card.Blue 3 ]
    (remove_card hand card)

let test_remove_card_only_removes_one _ =
  let card = make_card Card.Red 5 in
  let hand = [ card; card; make_card Card.Blue 3 ] in
  assert_equal ~printer:print_hand
    [ card; make_card Card.Blue 3 ]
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

(* Test Suite *)

let suite =
  "uno tests"
  >::: [
         "card to string: blue 7" >:: test_card_to_string_blue_7;
         "card to string: red 0" >:: test_card_to_string_red_0;
         "card to string: green 9" >:: test_card_to_string_green_9;
         "card to string: yellow 1" >:: test_card_to_string_yellow_1;
         "playable cards: same color match" >:: test_playable_same_color;
         "playable cards: same number match" >:: test_playable_same_number;
         "playable cards: no matches" >:: test_playable_none;
         "playable cards: all match" >:: test_playable_all;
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
       ]

let () = run_test_tt_main suite
