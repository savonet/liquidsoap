(** {2 HTTP Utils} *)

type event = [ `Write | `Read | `Both ]

type socket =
  < typ : string
  ; transport : transport
  ; file_descr : Unix.file_descr
  ; wait_for : ?log:(string -> unit) -> event -> float -> unit
  ; pending : bool
        (** Set when [read] can return data without [file_descr] being readable,
            e.g. bytes a TLS layer already decrypted, in which case
            [wait_for `Read] returns immediately. *)
  ; non_blocking : bool -> unit
        (** Switches the socket's blocking mode. Once non-blocking, [write]
            never waits: it accepts what fits, buffering what an encrypted
            transport has already encoded, and raises [EAGAIN] when it can
            accept nothing. *)
  ; write : Bytes.t -> int -> int -> int
  ; read : Bytes.t -> int -> int -> int
  ; closed : bool
  ; close : unit >

(** [handshake ~wait fd] runs the transport's handshake, with [fd] non-blocking,
    on a connection accepted with {!accept}, and closes [fd] when it fails.

    [wait] returns once [fd] is ready in that direction, and raises to give up,
    which bounds the handshake as a whole. A server handshake calls [wait `Read]
    before its first step, so that every step runs where [wait] resumes it. *)
and server =
  < transport : transport
  ; handshake : wait:([ `Read | `Write ] -> unit) -> Unix.file_descr -> socket >

and transport =
  < name : string
  ; protocol : string
  ; default_port : int
  ; connect :
      ?bind_address:string ->
      ?timeout:float ->
      ?prefer:[ `System_default | `Ipv4 | `Ipv6 ] ->
      string ->
      int ->
      socket
  ; server : server >

(** The [wait_for] of a socket whose [pending] flag is [pending]. *)
val wait_for :
  ?log:(string -> unit) ->
  pending:bool ->
  Unix.file_descr ->
  event ->
  float ->
  unit

(** Base unix connect *)
val connect :
  ?bind_address:string ->
  ?timeout:float ->
  ?prefer:[ `System_default | `Ipv4 | `Ipv6 ] ->
  string ->
  int ->
  Unix.file_descr

val accept :
  ?timeout:float -> Unix.file_descr -> Unix.file_descr * Unix.sockaddr

(** [server_setup ~log f] runs [f], the part of a server handshake that does not
    depend on the client, such as loading its certificate. Its failure fails
    every client, so it is logged at severe before being re-raised. *)
val server_setup : log:Log.t -> (unit -> 'a) -> 'a

val set_socket_default :
  read_timeout:float -> write_timeout:float -> Unix.file_descr -> unit

(** Unix transport and socket. *)
val unix_transport : transport

(** [close_on_collect] (default [true]) closes the file descriptor, with a
    warning, when the socket is collected while still open. *)
val unix_socket :
  ?close_on_collect:bool -> pos:Pos.t list -> Unix.file_descr -> socket

(** User-agent for liquidsoap *)
val user_agent : string

(** Whether a failed non-blocking socket write only means "try again later",
    across the platform variants of that condition. *)
val would_block : Unix.error -> bool

(** Basic detection of whether a path is an HTTP url. *)
val is_url : string -> bool

(** split arg=value&arg2=value2 into (arg, value) Hashtbl.t *)
val args_split : string -> (string, string) Hashtbl.t

(** Read with timeout. *)
val read : timeout:float -> socket -> int -> string

(** Read [len] bytes *)
val really_read : timeout:float -> socket -> int -> string

(** Read chunked data. *)
val read_chunked : timeout:float -> socket -> string * int

type auth = { user : string; password : string }

(** Split authentication string. Raises [Not_found] if failed. *)
val parse_auth : string -> auth
