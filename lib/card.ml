type color =
  | Red
  | Green
  | Blue
  | Yellow
  | Wild

type value =
  | Number of int
  | DrawTwo
  | DrawFour

type card = {
  color : color;
  value : value;
}

(** [create_deck ()] returns a full Uno number deck. AF: a [card list]
    represents an unshuffled Uno deck ordered by color then value. RI: every
    card has a number in range [0..9]. *)
let create_deck () : card list =
  let colors = [ Red; Green; Blue; Yellow ] in
  let single_zero color = [ { color; value = Number 0 } ] in
  let double_one_to_nine color =
    List.init 9 (fun i -> { color; value = Number (i + 1) }) |> fun cards ->
    cards @ cards
  in
  let double_special color =
    [ { color; value = DrawTwo }; { color; value = DrawTwo } ]
  in
  let wild_cards = List.init 4 (fun _ -> { color = Wild; value = DrawFour }) in
  List.concat_map
    (fun color ->
      single_zero color @ double_one_to_nine color @ double_special color)
    colors
  @ wild_cards

(** [color_to_string c] returns a one character string representation of [c]. *)
let color_to_string (c : color) : string =
  match c with
  | Red -> "R"
  | Green -> "G"
  | Blue -> "B"
  | Yellow -> "Y"
  | Wild -> "W"

(** [value_to_string v] returns a string representation of [v]. *)
let value_to_string (v : value) : string =
  match v with
  | Number n -> string_of_int n
  | DrawTwo -> "+2"
  | DrawFour -> "+4"

(** [card_to_string c] returns a short string representation of [c].*)
let card_to_string (card : card) : string =
  color_to_string card.color ^ value_to_string card.value
