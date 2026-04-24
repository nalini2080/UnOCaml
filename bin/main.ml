open Lwt.Infix
open Uno
open Game
open Card
open Network
open Protocol

(* ─────────────────────────────────────────────────────────────────────────
   Display helpers
   ───────────────────────────────────────────────────────────────────────── *)

let print_hand (hand : card list) =
  print_endline "Your hand:";
  List.iteri (fun i c -> Printf.printf "  [%d] %s\n" i (card_to_string c)) hand

let print_playable (playable : card list) =
  if playable = [] then
    print_endline
      "No playable cards. Please draw one card and play it if you can."
  else begin
    print_endline "Playable cards:";
    List.iter (fun c -> Printf.printf "  %s\n" (card_to_string c)) playable
  end

let top_card (st : state) =
  match st.discard_pile with
  | [] -> failwith "Invariant broken: empty discard pile"
  | c :: _ -> c

(* ─────────────────────────────────────────────────────────────────────────
   Apply a move to state
   ───────────────────────────────────────────────────────────────────────── *)

let apply_move (st : state) (player_idx : int) (move : message) : state =
  let player = st.players.(player_idx) in
  match move with
  | Play card ->
      let new_hand = remove_card player.hand card in
      st.players.(player_idx) <- { player with hand = new_hand };
      {
        st with
        discard_pile = card :: st.discard_pile;
        current_player = next_player st;
      }
  | Draw -> (
      match st.draw_pile with
      | [] -> { st with current_player = next_player st }
      | drawn :: rest ->
          st.players.(player_idx) <- { player with hand = drawn :: player.hand };
          { st with draw_pile = rest; current_player = next_player st })
  | _ -> st

(* ─────────────────────────────────────────────────────────────────────────
   Local-player turn Runs blocking input_line in a worker thread via
   Lwt_preemptive.detach so the Lwt scheduler remains free to flush network I/O
   concurrently.
   ───────────────────────────────────────────────────────────────────────── *)

let local_turn (st : state) (my_idx : int) : message Lwt.t =
  let player = st.players.(my_idx) in
  let top = top_card st in
  let playable = playable_cards player.hand top in
  Printf.printf "\n--- %s's turn ---\n" player.name;
  Printf.printf "Top card: %s\n\n" (card_to_string top);
  print_hand player.hand;
  print_newline ();
  print_playable playable;
  print_newline ();
  if playable = [] then Lwt.return Draw
  else begin
    Printf.printf "Enter a card (ex. R5, B0) or 'draw': %!";
    Lwt_preemptive.detach
      (fun () ->
        let rec read () =
          let input = String.trim (input_line stdin) in
          let lowered = String.lowercase_ascii input in
          if lowered = "draw" then Draw
          else
            match
              List.find_opt (fun c -> card_to_string c = input) playable
            with
            | Some card -> Play card
            | None ->
                Printf.printf "  '%s' is not valid. Try again: %!" input;
                read ()
        in
        read ())
      ()
  end

(* ───────────────────────────────────────────────────────────────────────── Win
   check
   ───────────────────────────────────────────────────────────────────────── *)

let winner (st : state) =
  Array.to_seq st.players
  |> Seq.find (fun p -> p.hand = [])
  |> Option.map (fun p -> p.name)

(* ─────────────────────────────────────────────────────────────────────────
   HOST game loop
   ───────────────────────────────────────────────────────────────────────── *)

let rec host_loop (conn : conn) (st : state) (my_idx : int) : unit Lwt.t =
  match winner st with
  | Some name ->
      Printf.printf "\n🎉 %s wins!\n%!" name;
      send conn (GameOver name)
  | None ->
      if st.current_player = my_idx then begin
        local_turn st my_idx >>= fun move ->
        let st' = apply_move st my_idx move in
        send conn move >>= fun () ->
        send conn (StateSync st') >>= fun () ->
        match winner st' with
        | Some name ->
            Printf.printf "\n🎉 %s wins!\n%!" name;
            send conn (GameOver name)
        | None -> host_loop conn st' my_idx
      end
      else begin
        Printf.printf "\nWaiting for opponent's move...\n%!";
        recv conn >>= function
        | None ->
            print_endline "Connection lost.";
            Lwt.return_unit
        | Some (Play _ as move) | Some (Draw as move) ->
            let opp_idx = 1 - my_idx in
            let st' = apply_move st opp_idx move in
            send conn (StateSync st') >>= fun () -> host_loop conn st' my_idx
        | Some _ ->
            print_endline "Unexpected message from guest.";
            Lwt.return_unit
      end

(* ─────────────────────────────────────────────────────────────────────────
   GUEST game loop
   ───────────────────────────────────────────────────────────────────────── *)

let rec guest_loop (conn : conn) (st : state) (my_idx : int) : unit Lwt.t =
  match winner st with
  | Some name ->
      Printf.printf "\n🎉 %s wins!\n%!" name;
      Lwt.return_unit
  | None ->
      if st.current_player = my_idx then begin
        local_turn st my_idx >>= fun move ->
        send conn move >>= fun () ->
        recv conn >>= function
        | Some (StateSync st') -> guest_loop conn st' my_idx
        | Some (GameOver name) ->
            Printf.printf "\n🎉 %s wins!\n%!" name;
            Lwt.return_unit
        | _ ->
            print_endline "Expected StateSync after move.";
            Lwt.return_unit
      end
      else begin
        Printf.printf "\nWaiting for opponent's move...\n%!";
        recv conn >>= function
        | Some (StateSync st') ->
            (match (st'.discard_pile, st.discard_pile) with
            | new_top :: _, old_top :: _ when new_top <> old_top ->
                Printf.printf "Opponent played: %s\n%!" (card_to_string new_top)
            | _ -> Printf.printf "Opponent drew a card.\n%!");
            guest_loop conn st' my_idx
        | Some (GameOver name) ->
            Printf.printf "\n🎉 %s wins!\n%!" name;
            Lwt.return_unit
        | None ->
            print_endline "Connection lost.";
            Lwt.return_unit
        | Some (Play _) | Some Draw -> (
            (* Host sends the move then immediately sends StateSync — skip the
               move and wait for the StateSync *)
            recv conn
            >>= function
            | Some (StateSync st') -> guest_loop conn st' my_idx
            | Some (GameOver name) ->
                Printf.printf "\n🎉 %s wins!\n%!" name;
                Lwt.return_unit
            | _ ->
                print_endline "Connection lost.";
                Lwt.return_unit)
      end

(* ─────────────────────────────────────────────────────────────────────────
   Entry point
   ───────────────────────────────────────────────────────────────────────── *)

let usage () =
  print_endline "Usage:";
  print_endline
    "  ./_build/default/bin/main.exe host <port> <your_name> <opponent_name>";
  print_endline
    "  ./_build/default/bin/main.exe join <host_ip> <port> <your_name>";
  exit 1

let () =
  if Array.length Sys.argv < 2 then usage ();
  match Sys.argv.(1) with
  | "host" ->
      if Array.length Sys.argv < 5 then usage ();
      let port = int_of_string Sys.argv.(2) in
      let my_name = Sys.argv.(3) in
      let opp_name = Sys.argv.(4) in
      Lwt_main.run
        begin
          host port >>= fun conn ->
          Printf.printf
            "Opponent connected! Starting game as player 0 (%s).\n%!" my_name;
          let st = init_game [ my_name; opp_name ] in
          (* Send initial state, then yield to let the scheduler flush it to the
             socket before local_turn blocks on stdin input. *)
          send conn (StateSync st) >>= fun () ->
          Lwt_unix.sleep 0.1 >>= fun () -> host_loop conn st 0
        end
  | "join" ->
      if Array.length Sys.argv < 5 then usage ();
      let addr = Sys.argv.(2) in
      let port = int_of_string Sys.argv.(3) in
      let my_name = Sys.argv.(4) in
      Printf.printf "Connecting to %s:%d...\n%!" addr port;
      Lwt_main.run
        begin
          join addr port >>= fun conn ->
          Printf.printf "Connected! Waiting for host to start the game...\n%!";
          recv conn >>= function
          | Some (StateSync st) ->
              let my_idx =
                Array.to_seqi st.players
                |> Seq.find (fun (_, p) -> p.name = my_name)
                |> Option.fold ~none:1 ~some:fst
              in
              Printf.printf "Game started! You are player %d (%s).\n%!" my_idx
                my_name;
              guest_loop conn st my_idx
          | _ ->
              print_endline "Did not receive initial state from host.";
              Lwt.return_unit
        end
  | _ -> usage ()
