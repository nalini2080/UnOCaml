open OUnit2
open Uno

(** Tests for Card.card_to_string *)
let test_card_to_string_blue_7 _ =
  let card = { Card.color = Card.Blue; Card.value = Card.Number 7 } in
  assert_equal "B7" (Card.card_to_string card)

let test_card_to_string_red_0 _ =
  let card = { Card.color = Card.Red; Card.value = Card.Number 0 } in
  assert_equal "R0" (Card.card_to_string card)

let test_card_to_string_green_9 _ =
  let card = { Card.color = Card.Green; Card.value = Card.Number 9 } in
  assert_equal "G9" (Card.card_to_string card)

let test_card_to_string_yellow_1 _ =
  let card = { Card.color = Card.Yellow; Card.value = Card.Number 1 } in
  assert_equal "Y1" (Card.card_to_string card)

let suite =
  "card_to_string tests" >::: [
    "blue 7" >:: test_card_to_string_blue_7;
    "red 0" >:: test_card_to_string_red_0;
    "green 9" >:: test_card_to_string_green_9;
    "yellow 1" >:: test_card_to_string_yellow_1;
  ]

let () = run_test_tt_main suite