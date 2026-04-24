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

val host : int -> conn Lwt.t
(** [host port] binds [port], prints a prompt, and blocks until exactly one
    client connects, then returns the connection. *)

val join : string -> int -> conn Lwt.t
(** [join addr port] connects to a server as a client. *)
