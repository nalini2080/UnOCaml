type conn = {
  ic : Lwt_io.input_channel;
  oc : Lwt_io.output_channel;
}
(** A live TCP connection to the other player. *)

val send : conn -> Protocol.message -> unit Lwt.t
(** [send conn msg] serialises [msg] and writes it as a single line. *)

val recv : conn -> Protocol.message option Lwt.t
(** [recv conn] reads one line and parses it. Returns [None] if the connection
    closed or the line is unparseable. *)

val host_multi : int -> int -> conn list Lwt.t
(** [host_multi port n] binds [port] and blocks until exactly [n] clients
    connect, returning connections in arrival order so that index [i]
    corresponds to player [i + 1]. *)

val host : int -> conn Lwt.t
(** [host port] binds [port], prints a prompt, and blocks until exactly one
    client connects, then returns the connection. *)

val join : string -> int -> conn Lwt.t
(** [join addr port] connects to a server as a client. *)
