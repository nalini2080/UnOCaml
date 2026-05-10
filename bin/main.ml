open Lwt.Infix
open Uno
open Game
open Card
open Network
open Protocol

(* Display helpers *)

(** print card code w/ card's UNO color. *)
let print_card_colored (c : card) =
  let text = " " ^ card_to_string c ^ " " in
  match c.color with
  | Red ->
      ANSITerminal.print_string [ ANSITerminal.white; ANSITerminal.on_red ] text
  | Blue ->
      ANSITerminal.print_string
        [ ANSITerminal.white; ANSITerminal.on_blue ]
        text
  | Green ->
      ANSITerminal.print_string
        [ ANSITerminal.white; ANSITerminal.on_green ]
        text
  | Yellow ->
      ANSITerminal.print_string
        [ ANSITerminal.black; ANSITerminal.on_yellow ]
        text
  | Wild ->
      ANSITerminal.print_string
        [ ANSITerminal.black; ANSITerminal.on_white ]
        text

(** Print cards in short rows so long hands do not wrap (ANSI background would
    smear across the line). At most 6 cards per row. *)
let print_card_row (cards : card list) =
  let max_per_row = 6 in
  let rec aux count cards =
    match cards with
    | [] -> print_newline ()
    | c :: rest ->
        if count = max_per_row then (
          print_newline ();
          print_newline ();
          aux 0 cards)
        else (
          print_card_colored c;
          print_string "  ";
          aux (count + 1) rest)
  in
  aux 0 cards

(* print all cards in the player's hand *)
let print_hand (hand : card list) =
  print_endline "Your hand:";
  print_card_row hand

(* prints cards that the player is allow to play *)
let print_playable (playable : card list) =
  if playable = [] then
    print_endline
      "No playable cards. Please draw one card and play it if you can."
  else begin
    print_endline "Playable cards:";
    print_card_row playable
  end

let prompt_color () : color =
  Printf.printf "Choose a color (R/G/B/Y): %!";
  let rec read () =
    let input = String.lowercase_ascii (String.trim (input_line stdin)) in
    match input with
    | "r" -> Red
    | "g" -> Green
    | "b" -> Blue
    | "y" -> Yellow
    | _ ->
        Printf.printf "Invalid. Enter r, g, b, or y: %!";
        read ()
  in
  read ()

let top_card (st : state) =
  match st.discard_pile with
  | [] -> failwith "Invariant broken: empty discard pile"
  | c :: _ -> c

(* Prints the number of cards in each player's hand. *)
let print_card_counts (st : state) =
  print_newline ();
  print_endline (card_counts_string st);
  print_newline ()

(* Apply a move to state *)
let apply_move (st : state) (player_idx : int) (move : message)
    (chosen_color : Card.color option) : state =
  let player = st.players.(player_idx) in
  match move with
  | Play card -> (
      (* Remove the played card from this player's hand. *)
      let new_hand = remove_card player.hand card in
      st.players.(player_idx) <- { player with hand = new_hand };
      let next_idx = next_player st in
      let st_after_play =
        {
          st with
          discard_pile = card :: st.discard_pile;
          active_color = chosen_color;
        }
      in
      match card.value with
      | DrawTwo ->
          let next_player_rec = st.players.(next_idx) in
          let drawn, remaining = draw_n 2 st_after_play.draw_pile in
          st.players.(next_idx) <-
            { next_player_rec with hand = drawn @ next_player_rec.hand };
          Printf.printf
            "%s was forced to draw 2 cards and their turn is skipped!\n%!"
            next_player_rec.name;
          {
            st_after_play with
            draw_pile = remaining;
            current_player =
              next_player { st_after_play with current_player = next_idx };
          }
          |> maybe_start_uno_challenge ~player_name:player.name
      | DrawFour ->
          let next_player_rec = st.players.(next_idx) in
          let drawn, remaining = draw_n 4 st_after_play.draw_pile in
          st.players.(next_idx) <-
            { next_player_rec with hand = drawn @ next_player_rec.hand };
          Printf.printf
            "%s was forced to draw 4 cards and their turn is skipped!\n%!"
            next_player_rec.name;
          {
            st_after_play with
            draw_pile = remaining;
            current_player =
              next_player { st_after_play with current_player = next_idx };
          }
          |> maybe_start_uno_challenge ~player_name:player.name
      | Reverse ->
        let new_dir =
          match st.direction with
          | Clockwise -> CounterClockwise
          | CounterClockwise -> Clockwise
        in
        let st_reversed = { st_after_play with direction = new_dir } in
        let next_idx' = next_player st_reversed in
        let n = Array.length st.players in
        if n = 2 then begin
          Printf.printf "Direction reversed — %s's turn is skipped!\n%!"
            st_reversed.players.(next_idx').name;
          let final_idx =
            next_player { st_reversed with current_player = next_idx' }
          in
          { st_reversed with current_player = final_idx }
          |> maybe_start_uno_challenge ~player_name:player.name
        end else begin
          Printf.printf "Direction reversed! %s goes next.\n%!"
            st_reversed.players.(next_idx').name;
          { st_reversed with current_player = next_idx' }
          |> maybe_start_uno_challenge ~player_name:player.name
        end
      | Skip ->
          Printf.printf "%s's turn was skipped!\n%!"
            st_after_play.players.(next_idx).name;
          let skip_to =
            next_player { st_after_play with current_player = next_idx }
          in
          { st_after_play with current_player = skip_to }
          |> maybe_start_uno_challenge ~player_name:player.name
      | _ ->
          { st_after_play with current_player = next_idx }
          |> maybe_start_uno_challenge ~player_name:player.name)
  | Draw -> (
      match st.draw_pile with
      | [] -> { st with current_player = next_player st; active_color = None }
      | drawn :: rest ->
          st.players.(player_idx) <- { player with hand = drawn :: player.hand };
          {
            st with
            draw_pile = rest;
            current_player = next_player st;
            uno_challenge = None;
          })
  | _ -> st

(* Local-player turn Runs blocking input_line in a worker thread via
   Lwt_preemptive.detach so the Lwt scheduler remains free to flush network I/O
   concurrently. *)
let local_turn (st : state) (my_idx : int) : (message * color option) Lwt.t =
  let player = st.players.(my_idx) in
  let top = top_card st in
  let playable = playable_cards player.hand top st.active_color in
  Printf.printf "\n--- %s's turn ---\n" player.name;
  print_string "Top card: ";
  print_card_colored top;
  print_newline ();
  print_newline ();
  print_hand player.hand;
  print_newline ();
  print_playable playable;
  print_newline ();
  if playable = [] then Lwt.return (Draw, None)
  else begin
    Printf.printf "Enter card or 'draw': %!";
    Lwt_preemptive.detach
      (fun () ->
        let rec read () =
          let input = String.trim (input_line stdin) in
          let input_lower = String.lowercase_ascii input in

          if input_lower = "draw" then Draw
          else if input_lower = "wild" then
            Play { color = Wild; value = WildCard }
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
                Printf.printf "Enter card or 'draw': %!";
                read ()
            | Some card ->
                if List.exists (fun c -> c = card) playable then Play card
                else (
                  print_endline
                    (card_to_string card
                   ^ " is not playable right now. Try again!");
                  Printf.printf "Enter card or 'draw': %!";
                  read ())
        in
        read ())
      ()
    >>= fun move ->
    match move with
    | Play card when card.color = Wild ->
        let color = prompt_color () in
        Lwt.return (move, Some color)
    | _ -> Lwt.return (move, None)
  end

let local_uno_reaction_timed (word : string) : bool Lwt.t =
  Printf.printf "⏱  You have 5 seconds — type the word now: %!";
  let typing_thread =
    Lwt_preemptive.detach
      (fun () ->
        let typed = String.trim (input_line stdin) in
        String.lowercase_ascii typed = String.lowercase_ascii word)
      ()
  in
  let timeout_thread = Lwt_unix.sleep 5.0 >|= fun () -> false in
  Lwt.pick [ typing_thread; timeout_thread ]

(* Win check *)

let winner (st : state) =
  Array.to_seq st.players
  |> Seq.find (fun p -> p.hand = [])
  |> Option.map (fun p -> p.name)

(* prints UNO challenge result. *)
let print_uno_outcome_from_message = function
  | UnoSafe (player, _) ->
      print_newline ();
      Printf.printf "%s typed the word in time — safe!\n%!" player
  | UnoCaught (opponent, target, _) ->
      print_newline ();
      if opponent = "timeout" then
        Printf.printf
          "Time's up! %s failed to type the word and draws 2 cards.\n%!" target
      else begin
        Printf.printf "%s typed first!\n%!" opponent;
        Printf.printf "%s caught %s!\n%!" opponent target;
        Printf.printf "%s draws 2 cards.\n%!" target
      end
  | _ -> ()

let maybe_print_round_header (st : state) (round : int) =
  if st.current_player = 0 then Printf.printf "\n=== Round %d ===\n" round

let next_round (old_state : state) (new_state : state) (round : int) : int =
  if old_state.current_player <> 0 && new_state.current_player = 0 then
    round + 1
  else round

let rec send_all (conns : conn list) (msg : message) : unit Lwt.t =
  match conns with
  | [] -> Lwt.return_unit
  | c :: rest -> send c msg >>= fun () -> send_all rest msg

let run_uno_challenge_host (conns : conn list) (st : state) (my_idx : int) :
    state Lwt.t =
  match st.uno_challenge with
  | None -> Lwt.return st
  | Some challenge ->
      let host_name = st.players.(my_idx).name in
      let target_name = challenge.target_player in
      Printf.printf "%s has UNO!\n%!" target_name;
      Printf.printf "Randomly chosen word is %s — %s has 5 seconds!\n%!"
        (String.uppercase_ascii challenge.word)
        target_name;
      send_all conns (UnoStart (target_name, challenge.word)) >>= fun () ->
      let success_thread =
        if target_name = host_name then local_uno_reaction_timed challenge.word
        else
          match find_player_index st.players target_name with
          | None -> Lwt.return false
          | Some target_idx ->
              let conn_idx = target_idx - 1 in
              let target_conn = List.nth conns conn_idx in
              let rec listen () =
                recv target_conn >>= function
                | Some (UnoResponse typed) ->
                    Lwt.return
                      (String.lowercase_ascii (String.trim typed)
                      = String.lowercase_ascii challenge.word)
                | Some _ -> listen ()
                | None -> Lwt.return false
              in
              Lwt.pick [ listen (); (Lwt_unix.sleep 5.0 >|= fun () -> false) ]
      in
      success_thread >>= fun succeeded ->
      print_newline ();
      let st_after =
        if succeeded then { st with uno_challenge = None }
        else
          let players = Array.copy st.players in
          match find_player_index players target_name with
          | Some i ->
              let drawn, remaining = draw_up_to_two st.draw_pile in
              players.(i) <-
                { (players.(i)) with hand = drawn @ players.(i).hand };
              { st with players; draw_pile = remaining; uno_challenge = None }
          | None -> { st with uno_challenge = None }
      in
      let outcome_message =
        if succeeded then begin
          Printf.printf "%s typed the word in time — safe!\n%!" target_name;
          UnoSafe (target_name, challenge.word)
        end
        else begin
          Printf.printf
            "Time's up! %s failed to type the word and draws 2 cards.\n%!"
            target_name;
          UnoCaught ("timeout", target_name, challenge.word)
        end
      in
      send_all conns outcome_message >>= fun () -> Lwt.return st_after

let rec guest_wait_for_state_sync (conn : conn) (my_name : string) :
    state option Lwt.t =
  recv conn >>= function
  | Some (StateSync st') -> Lwt.return_some st'
  | Some (Play _) -> guest_wait_for_state_sync conn my_name
  | Some Draw -> guest_wait_for_state_sync conn my_name
  | Some (ChooseColor _) -> guest_wait_for_state_sync conn my_name
  | Some (UnoStart (target, word)) ->
      Printf.printf "%s has UNO!\n%!" target;
      Printf.printf "Randomly chosen word is %s\n%!"
        (String.uppercase_ascii word);
      if my_name = target then begin
        local_uno_reaction_timed word >>= fun succeeded ->
        let typed = if succeeded then word else "" in
        send conn (UnoResponse typed) >>= fun () ->
        guest_wait_for_state_sync conn my_name
      end
      else begin
        Printf.printf "(%s has 5 seconds to type it.)\n%!" target;
        guest_wait_for_state_sync conn my_name
      end
  | Some (UnoSafe _ as msg) ->
      print_uno_outcome_from_message msg;
      guest_wait_for_state_sync conn my_name
  | Some (UnoCaught _ as msg) ->
      print_uno_outcome_from_message msg;
      guest_wait_for_state_sync conn my_name
  | Some (GameOver name) ->
      Printf.printf "\n🎉 %s wins!\n%!" name;
      Lwt.return_none
  | _ ->
      print_endline "Expected StateSync after move.";
      Lwt.return_none

(* HOST game loop *)

let rec host_loop (conns : conn list) (st : state) (my_idx : int) (round : int)
    : unit Lwt.t =
  match winner st with
  | Some name ->
      Printf.printf "\n🎉 %s wins!\n%!" name;
      send_all conns (GameOver name)
  | None ->
      maybe_print_round_header st round;
      print_card_counts st;
      if st.current_player = my_idx then begin
        local_turn st my_idx >>= fun (move, chosen_color) ->
        let st' = apply_move st my_idx move chosen_color in
        send_all conns move >>= fun () ->
        (match chosen_color with
          | Some c -> send_all conns (ChooseColor c)
          | None -> Lwt.return_unit)
        >>= fun () ->
        run_uno_challenge_host conns st' my_idx >>= fun st_after ->
        send_all conns (StateSync st_after) >>= fun () ->
        match winner st_after with
        | Some name ->
            Printf.printf "\n🎉 %s wins!\n%!" name;
            send_all conns (GameOver name)
        | None ->
            let round' = next_round st st_after round in
            host_loop conns st_after my_idx round'
      end
      else begin
        let guest_conn_idx = st.current_player - 1 in
        let guest_conn = List.nth conns guest_conn_idx in
        let guest_name = st.players.(st.current_player).name in
        Printf.printf "\nWaiting for %s's move…\n%!" guest_name;
        recv guest_conn >>= function
        | None ->
            Printf.printf "Connection lost (%s).\n%!" guest_name;
            Lwt.return_unit
        | Some (Play card as move) when card.color = Wild -> (
            let opp_idx = st.current_player in
            recv guest_conn >>= function
            | Some (ChooseColor c) ->
                let st' = apply_move st opp_idx move (Some c) in
                run_uno_challenge_host conns st' my_idx >>= fun st_after ->
                send_all conns (StateSync st_after) >>= fun () ->
                let round' = next_round st st_after round in
                host_loop conns st_after my_idx round'
            | _ ->
                print_endline "Expected color choice after wild.";
                Lwt.return_unit)
        | Some (Play _ as move) | Some (Draw as move) ->
            let opp_idx = st.current_player in
            let st' = apply_move st opp_idx move None in
            run_uno_challenge_host conns st' my_idx >>= fun st_after ->
            send_all conns (StateSync st_after) >>= fun () ->
            let round' = next_round st st_after round in
            host_loop conns st_after my_idx round'
        | Some _ ->
            print_endline "Unexpected message from guest.";
            Lwt.return_unit
      end

(* GUEST game loop *)
let rec guest_loop (conn : conn) (st : state) (my_idx : int) (round : int) :
    unit Lwt.t =
  match winner st with
  | Some name ->
      Printf.printf "\n🎉 %s wins!\n%!" name;
      Lwt.return_unit
  | None ->
      maybe_print_round_header st round;
      print_card_counts st;
      if st.current_player = my_idx then begin
        (* Guest turn: send local move *)
        local_turn st my_idx >>= fun (move, chosen_color) ->
        send conn move >>= fun () ->
        (match chosen_color with
          | Some c -> send conn (ChooseColor c)
          | None -> Lwt.return_unit)
        >>= fun () ->
        let my_name = st.players.(my_idx).name in
        guest_wait_for_state_sync conn my_name >>= function
        | Some st' ->
            let round' = next_round st st' round in
            guest_loop conn st' my_idx round'
        | None -> Lwt.return_unit
      end
      else begin
        (* Host turn: guest waits for messages *)
        Printf.printf "\nWaiting for opponent's move...\n%!";

        let my_name = st.players.(my_idx).name in
        guest_wait_for_state_sync conn my_name >>= function
        | Some st' ->
            (match (st'.discard_pile, st.discard_pile) with
            | new_top :: _, old_top :: _ when new_top <> old_top ->
                print_string "Opponent played: ";
                print_card_colored new_top;
                print_newline ();
                let my_old_count = List.length st.players.(my_idx).hand in
                let my_new_count = List.length st'.players.(my_idx).hand in
                (match new_top.value with
                | DrawTwo when my_new_count > my_old_count ->
                    Printf.printf
                      "You were forced to draw 2 cards and your turn is skipped!\n\
                       %!"
                | DrawFour when my_new_count > my_old_count ->
                    Printf.printf
                      "You were forced to draw 4 cards and your turn is skipped!\n\
                       %!"
                | _ -> ());
                flush stdout
            | _ -> Printf.printf "Opponent drew a card.\n%!");
            let round' = next_round st st' round in
            guest_loop conn st' my_idx round'
        | None -> Lwt.return_unit
      end

(* Entry point *)

let usage () =
  print_endline "Usage (4-player, same device):";
  print_endline
    "  Terminal 1 (host):  ./_build/default/bin/main.exe host <port> <name1> \
     <name2> <name3> <name4>";
  print_endline
    "  Terminal 2:         ./_build/default/bin/main.exe join 127.0.0.1 <port> \
     <name2>";
  print_endline
    "  Terminal 3:         ./_build/default/bin/main.exe join 127.0.0.1 <port> \
     <name3>";
  print_endline
    "  Terminal 4:         ./_build/default/bin/main.exe join 127.0.0.1 <port> \
     <name4>";
  exit 1

let () =
  Random.self_init ();
  if Array.length Sys.argv < 2 then usage ();
  match Sys.argv.(1) with
  | "host" ->
      if Array.length Sys.argv < 7 then usage ();
      let port = int_of_string Sys.argv.(2) in
      let names = [ Sys.argv.(3); Sys.argv.(4); Sys.argv.(5); Sys.argv.(6) ] in
      let my_name = List.hd names in
      let num_guests = List.length names - 1 in
      Lwt_main.run
        begin
          host_multi port num_guests >>= fun conns ->
          Printf.printf "All players connected! Starting game as %s.\n%!"
            my_name;
          let st = init_game names in
          send_all conns (StateSync st) >>= fun () ->
          Lwt_unix.sleep 0.1 >>= fun () -> host_loop conns st 0 1
        end
  | "join" ->
      if Array.length Sys.argv < 5 then usage ();
      let addr = Sys.argv.(2) in
      let port = int_of_string Sys.argv.(3) in
      let my_name = Sys.argv.(4) in
      Printf.printf "Connecting to %s:%d…\n%!" addr port;
      Lwt_main.run
        begin
          join addr port >>= fun conn ->
          Printf.printf "Connected! Waiting for host to start the game…\n%!";
          recv conn >>= function
          | Some (StateSync st) ->
              let my_idx =
                Array.to_seqi st.players
                |> Seq.find (fun (_, p) -> p.name = my_name)
                |> Option.fold ~none:1 ~some:fst
              in
              Printf.printf "Game started! You are player %d (%s).\n%!" my_idx
                my_name;
              guest_loop conn st my_idx 1
          | _ ->
              print_endline "Did not receive initial state from host.";
              Lwt.return_unit
        end
  | _ -> usage ()
