open Uno

let () =
  let state = Game.init_game [ "Player1"; "Player2" ] in
  Game.game_loop state
