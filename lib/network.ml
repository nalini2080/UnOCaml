open Lwt.Infix

type conn = {
  ic : Lwt_io.input_channel;
  oc : Lwt_io.output_channel;
}

(* ── send / recv ─────────────────────────────────────────────────────────── *)

let send conn msg = Lwt_io.write_line conn.oc (Protocol.message_to_string msg)

let recv conn =
  Lwt.catch
    (fun () ->
      Lwt_io.read_line_opt conn.ic >>= function
      | None -> Lwt.return_none (* connection closed cleanly *)
      | Some line -> (
          match Protocol.message_of_string line with
          | msg -> Lwt.return_some msg
          | exception _ -> Lwt.return_none)) (* unparseable line *)
    (fun _ -> Lwt.return_none)
(* any I/O error *)

(* ── host ────────────────────────────────────────────────────────────────── *)

(** [host port] listens on [port] and resolves on the first connection. *)
let host port =
  let addr = Unix.ADDR_INET (Unix.inet_addr_any, port) in
  let promise, resolver = Lwt.wait () in
  let _server =
    Lwt_io.establish_server_with_client_address addr
      (fun _client_addr (ic, oc) ->
        (* Wake the waiter only for the very first connection *)
        if Lwt.is_sleeping promise then Lwt.wakeup_later resolver { ic; oc };
        (* Keep this handler alive until the game is over *)
        promise >>= fun _ -> Lwt.return_unit)
  in
  Printf.printf "Waiting for opponent on port %d …\n%!" port;
  promise

(* ── join ────────────────────────────────────────────────────────────────── *)

let join addr port =
  let sockaddr = Unix.ADDR_INET (Unix.inet_addr_of_string addr, port) in
  Lwt_io.open_connection sockaddr >>= fun (ic, oc) -> Lwt.return { ic; oc }
