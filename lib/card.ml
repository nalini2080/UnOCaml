(** AF: A [color] represents one of the four UNO card colors, or [Wild] for
    cards that can be played on any color. RI: None *)
type color =
  | Red
  | Green
  | Blue
  | Yellow
  | Wild

(** AF: A [value] represents the face value of an UNO card. [Number n]
    represents a numeric card with value [n]. Special cards represent their
    corresponding UNO action. RI: [Number n] requires [0 <= n <= 9]. *)

type value =
  | Number of int
  | DrawTwo
  | DrawFour
  | Reverse
  | Skip
  | WildCard

(** AF: A [card] represents a single UNO card with a color and a value. A wild
    card has [color = Wild]. RI: If [color = Wild] then [value] must be
    [WildCard] or [DrawFour]. If [color <> Wild] then [value] must not be
    [WildCard] or [DrawFour]. *)

type card = {
  color : color;
  value : value;
}

(** [create_deck ()] returns a full Uno deck. AF: a [card list] represents an
    unshuffled Uno deck ordered by color then value. RI: number cards have a
    value in range [0..9]. *)
let create_deck () : card list =
  let colors = [ Red; Green; Blue; Yellow ] in
  let single_zero color = [ { color; value = Number 0 } ] in
  let double_one_to_nine color =
    List.init 9 (fun i -> { color; value = Number (i + 1) }) |> fun cards ->
    cards @ cards
  in
  let double_special color =
    [
      { color; value = DrawTwo };
      { color; value = DrawTwo };
      { color; value = Reverse };
      { color; value = Reverse };
      { color; value = Skip };
      { color; value = Skip };
    ]
  in
  let wild_cards =
    List.init 4 (fun _ -> { color = Wild; value = DrawFour })
    @ List.init 4 (fun _ -> { color = Wild; value = WildCard })
  in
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
  | Reverse -> "Rev"
  | Skip -> "Skip"
  | WildCard -> "ild"

(** [card_to_string c] returns a short string representation of [c].*)
let card_to_string (card : card) : string =
  color_to_string card.color ^ value_to_string card.value

(** [card_of_string s] parses a short code like [R5], [B0], [W+4]. Raises on bad
    input. *)
let card_of_string s =
  if String.length s < 1 then failwith ("Bad card: " ^ s);
  let s = String.uppercase_ascii s in
  let color_of_char = function
    | 'R' -> Red
    | 'G' -> Green
    | 'B' -> Blue
    | 'Y' -> Yellow
    | 'W' -> Wild
    | c -> failwith (Printf.sprintf "Unknown color: %c" c)
  in
  let color = color_of_char s.[0] in
  let rest = String.sub s 1 (String.length s - 1) in
  let value =
    match rest with
    | "+2" -> DrawTwo
    | "+4" -> DrawFour
    | "REV" -> Reverse
    | "SKIP" -> Skip
    | "ILD" -> WildCard
    | n -> Number (int_of_string n)
  in
  { color; value }
