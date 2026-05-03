open Card
open Game

(* ── Types ──────────────────────────────────────────────────────────────── *)

(** Messages sent as one line over TCP between host and guest. *)
type message =
  | Play of card
  | Draw
  | StateSync of state
  | GameOver of string
  | UnoStart of string * string  (** UNO challenge *)
  | UnoResponse of string  (** Guest tells host what word they typed. *)
  | UnoSafe of string * string  (** UNO player typed first *)
  | UnoCaught of string * string * string  (** Opponent typed first *)
  | ChooseColor of color

(* ── Card helpers ───────────────────────────────────────────────────────── *)

let color_of_char = function
  | 'R' -> Red
  | 'G' -> Green
  | 'B' -> Blue
  | 'Y' -> Yellow
  | 'W' -> Wild
  | c -> failwith (Printf.sprintf "Unknown color: %c" c)

let card_of_string s =
  if String.length s < 1 then failwith ("Bad card: " ^ s);
  let color = color_of_char s.[0] in
  let rest = String.sub s 1 (String.length s - 1) in
  let value =
    match rest with
    | "+2" -> DrawTwo
    | "+4" -> DrawFour
    | n -> Number (int_of_string n)
  in
  { color; value }
(* ── State serialisation ────────────────────────────────────────────────── *)
(*
   Wire format (fields separated by '|'):
     PLAYERS | CURRENT | DIRECTION | DRAW_PILE | DISCARD_PILE | UNO

   PLAYERS      = player;player;...
   player       = name:card,card,...
   CURRENT      = int
   DIRECTION    = CW | CCW
   DRAW_PILE    = card,card,...    (may be empty)
   DISCARD_PILE = card,card,...
   UNO          = NONE | player~word
*)

let cards_to_str cs = String.concat "," (List.map card_to_string cs)

let cards_of_str s =
  if s = "" then [] else List.map card_of_string (String.split_on_char ',' s)

let player_to_str (p : player) = p.name ^ ":" ^ cards_to_str p.hand

let player_of_str s =
  match String.index_opt s ':' with
  | None -> failwith ("Bad player: " ^ s)
  | Some i ->
      {
        name = String.sub s 0 i;
        hand = cards_of_str (String.sub s (i + 1) (String.length s - i - 1));
      }

(* Converts the full game state into a string so it can be sent *)
let state_to_str (st : state) =
  let players_s =
    Array.to_list st.players |> List.map player_to_str |> String.concat ";"
  in
  let dir_s =
    match st.direction with
    | Clockwise -> "CW"
    | CounterClockwise -> "CCW"
  in
  let color_s =
    match st.active_color with
    | None -> "NONE"
    | Some c -> color_to_string c
  in
  String.concat "|"
    [
      players_s;
      string_of_int st.current_player;
      dir_s;
      cards_to_str st.draw_pile;
      cards_to_str st.discard_pile;
      (match st.uno_challenge with
      | None -> "NONE" (*internal placeholder *)
      | Some c -> c.target_player ^ "~" ^ c.word);
      color_s;
    ]

(* Converts a string back into a game state after it is received *)
let state_of_str s =
  match String.split_on_char '|' s with
  | [ ps; cur; dir; draw; disc; uno; color_s ] ->
      {
        players =
          String.split_on_char ';' ps |> List.map player_of_str |> Array.of_list;
        current_player = int_of_string cur;
        direction =
          (match dir with
          | "CW" -> Clockwise
          | _ -> CounterClockwise);
        draw_pile = cards_of_str draw;
        discard_pile = cards_of_str disc;
        uno_challenge =
          (if uno = "NONE" then None
           else
             match String.split_on_char '~' uno with
             | [ target_player; word ] -> Some { target_player; word }
             | _ -> failwith ("Bad UNO challenge: " ^ uno));
        active_color =
          (match color_s with
          | "NONE" -> None
          | "R" -> Some Red
          | "G" -> Some Green
          | "B" -> Some Blue
          | "Y" -> Some Yellow
          | _ -> None);
      }
  | _ -> failwith ("Bad state: " ^ s)

(* ── Message serialisation ──────────────────────────────────────────────── *)

(** turns message into line of text before send. *)
let message_to_string = function
  | Play c -> "PLAY " ^ card_to_string c
  | Draw -> "DRAW"
  | StateSync s -> "STATE " ^ state_to_str s
  | GameOver w -> "GAMEOVER " ^ w
  | UnoStart (player, word) -> "UNOSTART " ^ player ^ "|" ^ word
  | UnoResponse word -> "UNORESPONSE " ^ word
  | UnoSafe (player, word) -> "UNOSAFE " ^ player ^ "|" ^ word
  | UnoCaught (opponent, target, word) ->
      "UNOCAUGHT " ^ opponent ^ "|" ^ target ^ "|" ^ word
  | ChooseColor c -> "COLOR " ^ color_to_string c

(** parses received line back into a [message]. *)
let message_of_string raw =
  let s = String.trim raw in
  let split_first str =
    match String.index_opt str ' ' with
    | None -> (str, "")
    | Some i ->
        (String.sub str 0 i, String.sub str (i + 1) (String.length str - i - 1))
  in
  match split_first s with
  | "PLAY", rest -> Play (card_of_string rest)
  | "DRAW", _ -> Draw
  | "STATE", rest -> StateSync (state_of_str rest)
  | "GAMEOVER", rest -> GameOver rest
  | "UNOSTART", rest -> (
      (* player|word *)
      match String.split_on_char '|' rest with
      | [ player; word ] -> UnoStart (player, word)
      | _ -> failwith ("Bad UNOSTART: " ^ rest))
  | "UNORESPONSE", rest -> UnoResponse rest (* the typed word only *)
  | "UNOSAFE", rest -> (
      (* player|word *)
      match String.split_on_char '|' rest with
      | [ player; word ] -> UnoSafe (player, word)
      | _ -> failwith ("Bad UNOSAFE: " ^ rest))
  | "UNOCAUGHT", rest -> (
      (* pponent|uno_player|word *)
      match String.split_on_char '|' rest with
      | [ opponent; target; word ] -> UnoCaught (opponent, target, word)
      | _ -> failwith ("Bad UNOCAUGHT: " ^ rest))
  | "COLOR", rest ->
      let color =
        match rest with
        | "R" -> Red
        | "G" -> Green
        | "B" -> Blue
        | "Y" -> Yellow
        | c -> failwith ("Unknown color: " ^ c)
      in
      ChooseColor color
  | cmd, _ -> failwith ("Unknown message: " ^ cmd)
