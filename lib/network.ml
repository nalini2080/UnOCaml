(* open Lwt.Infix

   type conn = { ic : Lwt_io.input_channel; oc : Lwt_io.output_channel; }

   (* ── send / recv ───────────────────────────────────────────────────────────
   *)

   let send conn msg = Lwt_io.write_line conn.oc (Protocol.message_to_string
   msg)

   let recv conn = Lwt.catch (fun () -> Lwt_io.read_line conn.ic >>= fun line ->
   match Protocol.message_of_string line with | msg -> Lwt.return_some msg |
   exception _ -> Lwt.return_none) (fun _ -> Lwt.return_none)

   (* ── host ──────────────────────────────────────────────────────────────────
   *)

   (** [host port] listens on [port] and resolves on the first connection. *)
   let host port = let addr = Unix.ADDR_INET (Unix.inet_addr_any, port) in let
   promise, resolver = Lwt.wait () in let _server =
   Lwt_io.establish_server_with_client_address addr (fun _client_addr (ic, oc)
   -> (* Wake the waiter only for the very first connection *) if
   Lwt.is_sleeping promise then Lwt.wakeup_later resolver { ic; oc }; (* Keep
   this handler alive until the game is over *) promise >>= fun _ ->
   Lwt.return_unit) in Printf.printf "Waiting for opponent on port %d …\n%!"
   port; promise

   (* join *)

   let join addr port = let sockaddr = Unix.ADDR_INET (Unix.inet_addr_of_string
   addr, port) in Lwt_io.open_connection sockaddr >>= fun (ic, oc) -> Lwt.return
   { ic; oc } *)

open Lwt.Infix

type conn = {
  ic : Lwt_io.input_channel;
  oc : Lwt_io.output_channel;
}

(* send / recv *)

let send conn msg = Lwt_io.write_line conn.oc (Protocol.message_to_string msg)

let recv conn =
  Lwt.catch
    (fun () ->
      Lwt_io.read_line conn.ic >>= fun line ->
      match Protocol.message_of_string line with
      | msg -> Lwt.return_some msg
      | exception _ -> Lwt.return_none)
    (fun _ -> Lwt.return_none)

(* host *)

(** [host port] binds [port], waits for one client to connect, and returns the
    connection. Uses raw Lwt_unix accept so the socket stays open for the entire
    game. *)
let host_multi port n =
  let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt fd Unix.SO_REUSEADDR true;
  let addr = Unix.ADDR_INET (Unix.inet_addr_any, port) in
  Lwt_unix.bind fd addr >>= fun () ->
  Lwt_unix.listen fd n;
  Printf.printf "Waiting for %d player(s) on port %d …\n%!" n port;
  let rec accept_n remaining acc =
    if remaining = 0 then Lwt.return (List.rev acc)
    else
      Lwt_unix.accept fd >>= fun (client_fd, _) ->
      let connected_so_far = n - remaining + 1 in
      Printf.printf "Player connected (%d / %d)\n%!" connected_so_far n;
      let ic = Lwt_io.of_fd ~mode:Lwt_io.input client_fd in
      let oc = Lwt_io.of_fd ~mode:Lwt_io.output client_fd in
      accept_n (remaining - 1) ({ ic; oc } :: acc)
  in
  accept_n n []

let host port = host_multi port 1 >|= List.hd

(* join *)

let join addr port =
  let sockaddr = Unix.ADDR_INET (Unix.inet_addr_of_string addr, port) in
  Lwt_io.open_connection sockaddr >>= fun (ic, oc) -> Lwt.return { ic; oc }
