open OUnit2
open Uno
open Game

(* Helper functions *)

(** [make_card] makes a card with [color] and [number]. . *)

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
         "deck: correct size" >:: test_deck_size;
         "deck: has wild cards" >:: test_deck_has_wild_cards;
         "deck: has draw fours" >:: test_deck_has_draw_fours;
         "deck: has plain wilds" >:: test_deck_has_plain_wilds;
         "deck: no wild numbers" >:: test_deck_no_wild_numbers;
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
