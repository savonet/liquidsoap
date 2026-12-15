(*****************************************************************************

    Liquidsoap, a programmable stream generator.
    Copyright 2003-2016 Savonet team

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details, fully stated in the COPYING
    file at the root of the liquidsoap distribution.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301  USA

  *****************************************************************************)

let conf_harbor =
  Dtools.Conf.void
    ~p:(Configure.conf#plug "harbor")
    "Harbor settings (Icecast/shoutcast stream receiver)."

let conf_harbor_bind_addrs =
  Dtools.Conf.list
    ~p:(conf_harbor#plug "bind_addrs")
    ~d:["0.0.0.0"] "IP addresses on which the harbor should listen."

let conf_harbor_max_conn =
  Dtools.Conf.int
    ~p:(conf_harbor#plug "max_connections")
    ~d:128
    "Maximum number of connections whose request is still being read, per \
     port. Further connections on that port are closed until one of them is \
     done. Also the backlog of connections waiting to be accepted."

let conf_pass_verbose =
  Dtools.Conf.bool
    ~p:(conf_harbor#plug "verbose")
    ~d:false "Display passwords, for debugging."

let conf_redacted_keys =
  Dtools.Conf.list
    ~p:(conf_harbor#plug "redacted_keys")
    ~d:["pass"; "password"; "authorization"; "proxy-authorization"]
    "Query arguments, headers and JSON fields whose value is logged as \
     `<redacted>` unless `settings.harbor.verbose` is set. Names are \
     case-insensitive."

let conf_revdns =
  Dtools.Conf.bool
    ~p:(conf_harbor#plug "reverse_dns")
    ~d:false
    "Perform reverse DNS lookup to get the client's hostname from its IP."

let conf_icy_metadata =
  Dtools.Conf.list
    ~p:(conf_harbor#plug "icy_formats")
    ~d:
      [
        "audio/mpeg";
        "audio/aacp";
        "audio/aac";
        "audio/x-aac";
        "audio/wav";
        "audio/wave";
        "audio/flac";
        "audio/x-flac";
      ]
    "Content-type (mime) of formats which allow shout metadata update."

let conf_map_song_metadata =
  Dtools.Conf.bool
    ~p:(conf_harbor#plug "map_song_metadata")
    ~d:true
    "If `true`, `\"song\"` metadata in icecast metadata update is mapped to \
     `\"title\"` unless on of: `\"artist\"` or `\"title\"` metadata is also \
     passed in which case `\"song\"` metadata is removed as it usually \
     contains redundant info that confuses the system. Metadata are passed \
     as-is when `false`."

let conf_timeout =
  Dtools.Conf.float
    ~p:(conf_harbor#plug "timeout")
    ~d:120. "Timeout for network operations (in seconds)."

let conf_header_timeout =
  Dtools.Conf.float
    ~p:(conf_harbor#plug "header_timeout")
    ~d:15.
    "Maximum time from the connection for a client to complete its TLS \
     handshake, if any, and send its request (head, websocket hello, admin \
     body) before it is handed off or authenticated (in seconds)."

let conf_max_header_size =
  Dtools.Conf.int
    ~p:(conf_harbor#plug "max_header_size")
    ~d:65536
    "Maximum size of a request's line and headers, and of a websocket hello, \
     in bytes. A larger request is refused."

let conf_max_admin_body_size =
  Dtools.Conf.int
    ~p:(conf_harbor#plug "max_admin_body_size")
    ~d:65536
    "Maximum size of the body of an `/admin` request, such as a metadata \
     update, in bytes. A larger request is refused."

let conf_accept_timeout =
  Dtools.Conf.float
    ~p:(conf_harbor#plug "accept_timeout")
    ~d:3. "Timeout for network accept operations (in seconds)."

let log = Log.make ["harbor"]

(* Secrets a client sends are logged as [<redacted>] unless
   [settings.harbor.verbose] is set: every log line that can carry one goes
   through these functions. *)
let redacted = "<redacted>"
let redact_secret secret = if conf_pass_verbose#get then secret else redacted

let is_secret_name name =
  let name = String.lowercase_ascii name in
  List.exists
    (fun key -> String.lowercase_ascii key = name)
    conf_redacted_keys#get

let redact_field (name, value) =
  if is_secret_name name then (name, redact_secret value) else (name, value)

(* Keys are url-decoded as [Liq_http.args_split] does, since an encoded
   [pa%73s] authenticates too. *)
let is_secret_arg key =
  try is_secret_name (Lang_string.url_decode key) with _ -> false

(* An argument can be followed by the rest of a request line, which starts at
   the first blank. *)
let redact_arg arg =
  match String.index_opt arg '=' with
    | Some equal when is_secret_arg (String.sub arg 0 equal) ->
        let is_blank c = c = ' ' || c = '\t' in
        let rec value_end i =
          if i = String.length arg || is_blank arg.[i] then i
          else value_end (i + 1)
        in
        let value_end = value_end equal in
        String.sub arg 0 (equal + 1)
        ^ redacted
        ^ String.sub arg value_end (String.length arg - value_end)
    | _ -> arg

let redact_uri uri =
  match String.index_opt uri '?' with
    | Some question when not conf_pass_verbose#get ->
        let query =
          String.sub uri (question + 1) (String.length uri - question - 1)
        in
        String.sub uri 0 (question + 1)
        ^ String.concat "&"
            (List.map redact_arg (String.split_on_char '&' query))
    | _ -> uri

(* A request line that failed to parse can be an X-audiocast one, whose
   second word is the password. *)
let redact_request_line line =
  if conf_pass_verbose#get then line
  else (
    match String.split_on_char ' ' line with
      | verb :: _ :: _ -> verb ^ " " ^ redacted
      | _ -> redacted)

let rec redact_json : Json.t -> Json.t = function
  | `Assoc fields ->
      `Assoc
        (List.map
           (fun (name, value) ->
             if is_secret_name name then (name, `String redacted)
             else (name, redact_json value))
           fields)
  | `Tuple values -> `Tuple (List.map redact_json values)
  | json -> json

let redact_json_string s =
  if conf_pass_verbose#get then s
  else (
    try Json.to_string ~compact:true (redact_json (Json.from_string s))
    with _ -> redacted)

module Http = Liq_http

type login_args = {
  socket : Http.socket;
  meth : string;
  uri : string;
  query : (string * string) list;
  user : string;
  password : string;
  credentials : bool;
  headers : (string * string) list;
}

exception Refused of Harbor_refusal.t

module type Transport_t = sig
  type socket = Http.socket

  val file_descr_of_socket : socket -> Unix.file_descr
  val read : socket -> bytes -> int -> int -> int
  val write : socket -> bytes -> int -> int -> int
  val close : socket -> unit

  module Io : Duppy.Io_t with type socket = socket
  module Websocket : Websocket.Websocket_t with type socket = socket
end

module Http_transport = struct
  type socket = Http.socket

  let file_descr_of_socket socket = socket#file_descr
  let read socket = socket#read
  let write socket = socket#write
  let close socket = socket#close

  module Duppy_transport : Duppy.Transport_t with type t = Http.socket = struct
    type t = Http.socket

    let sock socket = socket#file_descr
    let pending socket = socket#pending
    let read = read
    let write = write
  end

  module Io = Duppy.MakeIo (Duppy_transport)

  module Websocket_transport = struct
    type socket = Http.socket

    let read = read
    let read_retry socket = Extralib.read_retry socket#read
    let write = write
  end

  module Websocket = Websocket.Make (Websocket_transport)
end

module type T = sig
  type socket

  exception Retry
  exception Assoc of string
  exception Not_authenticated
  exception Unknown_codec
  exception Mount_taken
  exception Websocket_closed
  exception Protocol_not_supported of string

  (* Generic *)

  val file_descr_of_socket : socket -> Unix.file_descr
  val read : socket -> bytes -> int -> int -> int
  val write : socket -> bytes -> int -> int -> int
  val close : socket -> unit

  (* Http Server *)

  type http_verb = [ `Get | `Post | `Put | `Delete | `Head | `Options ]

  type reply =
    | Close of (unit -> string)
    | Relay of string * (unit -> unit)
    | Custom

  exception Reply of reply

  type http_handler =
    protocol:string ->
    meth:http_verb ->
    data:(float -> string) ->
    headers:(string * string) list ->
    query:(string * string) list ->
    query_string:string ->
    socket:socket ->
    string ->
    reply

  val verb_of_string : string -> http_verb
  val string_of_verb : http_verb -> string
  val mk_simple : string -> unit -> string
  val simple_reply : string -> 'a

  (** An HTML error page that carries the Basic authentication challenge. *)
  val challenge_page : int -> string -> string -> string

  val reply : (unit -> string) -> 'a
  val custom : unit -> 'a

  type route_path = [ `Literal of string | `Regexp of Lang.regexp ]
  type registration

  val add_http_handler :
    ?override:bool ->
    pos:Pos.t list ->
    transport:Http.transport ->
    port:int ->
    verb:http_verb ->
    path:route_path ->
    http_handler ->
    registration

  val remove_http_handler : registration -> unit

  (* Source input *)

  type relay_info = {
    uri : string;
    groups : (string * string) list;
    stype : string;
    headers : (string * string) list;
    read : (socket -> bytes -> int -> int -> int) option;
    socket : socket;
  }

  class virtual source : object
    inherit Source.source
    method virtual relay : relay_info -> unit -> unit
    method virtual encode_metadata : Frame.metadata -> unit
    method virtual login : string * (login_args -> bool)
    method virtual icy_charset : string option
    method virtual meta_charset : string option
    method virtual get_mime_type : string option
  end

  type source_handler = {
    relay : relay_info -> unit -> unit;
    login : string * (login_args -> bool);
    icy_charset : string option;
    meta_charset : string option;
    mutable encode_metadata : mount:string -> Frame.metadata -> unit;
    get_mime_type : mount:string -> string option;
  }

  val http_auth_check :
    ?query:(string * string) list ->
    meth:string ->
    uri:string ->
    login:string * (login_args -> bool) ->
    socket ->
    (string * string) list ->
    unit

  val relayed : string -> (unit -> unit) -> 'a

  val add_source :
    pos:Pos.t list ->
    transport:Http.transport ->
    port:int ->
    mountpoint:Lang.regexp ->
    icy:bool ->
    source_handler ->
    unit

  val remove_source : port:int -> mountpoint:Lang.regexp -> unit -> unit
end

module Make (T : Transport_t) : T with type socket = T.socket = struct
  module Websocket = T.Websocket
  module Task = Scheduler.Task
  module Io = T.Io

  type socket = T.socket

  let file_descr_of_socket = T.file_descr_of_socket
  let read = T.read
  let write = T.write
  let close = T.close

  let protocol_name h =
    Printf.sprintf "%s/%s" h.Io.socket#transport#protocol
      h.Io.socket#transport#name

  (* Define what we need as a source *)

  (** Raised when source needs to retry read. *)
  exception Retry

  type relay_info = {
    uri : string;
    groups : (string * string) list;
    stype : string;
    headers : (string * string) list;
    read : (socket -> bytes -> int -> int -> int) option;
    socket : socket;
  }

  class virtual source =
    object
      inherit Source.source ~name:"input.harbor" ()
      method virtual relay : relay_info -> unit -> unit
      method virtual encode_metadata : Frame.metadata -> unit
      method virtual login : string * (login_args -> bool)
      method virtual icy_charset : string option
      method virtual meta_charset : string option
      method virtual get_mime_type : string option
    end

  type source_handler = {
    relay : relay_info -> unit -> unit;
    login : string * (login_args -> bool);
    icy_charset : string option;
    meta_charset : string option;
    mutable encode_metadata : mount:string -> Frame.metadata -> unit;
    get_mime_type : mount:string -> string option;
  }

  type sources = (Lang.regexp * source_handler) list Atomic.t
  type http_verb = [ `Get | `Post | `Put | `Delete | `Head | `Options ]
  type source_type = [ `Put | `Post | `Source | `Xaudiocast | `Shout ]

  (** A client's request, until it is handed over:
      - [deadline]: a [Unix.gettimeofday] time bounding what the server reads;
      - [release_slot]: gives back the port slot the client holds meanwhile;
      - [handed_over]: set once a source owns the client's socket. *)
  type request = {
    deadline : float;
    release_slot : unit -> unit;
    handed_over : bool Atomic.t;
  }

  type refusals = { mutable last_logged : float; mutable count : int }

  type verb =
    [ `Get | `Post | `Put | `Delete | `Head | `Options | `Source | `Shout ]

  let verb_of_string s =
    match String.uppercase_ascii s with
      | "GET" -> `Get
      | "POST" -> `Post
      | "PUT" -> `Put
      | "DELETE" -> `Delete
      | "HEAD" -> `Head
      | "OPTIONS" -> `Options
      | _ -> raise Not_found

  let verb_or_source_of_string s =
    match String.uppercase_ascii s with
      | "SOURCE" -> `Source
      | _ -> verb_of_string s

  let string_of_verb = function
    | `Get -> "GET"
    | `Post -> "POST"
    | `Put -> "PUT"
    | `Delete -> "DELETE"
    | `Head -> "HEAD"
    | `Options -> "OPTIONS"
    | _ -> assert false

  let string_of_any_verb = function
    | `Source -> "SOURCE"
    | `Shout -> "ICY"
    | `Get -> "GET"
    | `Post -> "POST"
    | `Put -> "PUT"
    | `Delete -> "DELETE"
    | `Head -> "HEAD"
    | `Options -> "OPTIONS"

  type protocol =
    [ `Http_10
    | `Http_11
    | `Ice_10
    | `Icy
    | `Xaudiocast_uri of string
    | `Websocket ]

  let string_of_protocol : protocol -> string = function
    | `Http_10 -> "HTTP/1.0"
    | `Http_11 -> "HTTP/1.1"
    | `Ice_10 -> "ICE/1.0"
    | `Icy -> "ICY"
    | `Xaudiocast_uri uri -> Printf.sprintf "X-AUDIOCAST (%s)" uri
    | `Websocket -> "WEBSOCKET"

  type reply =
    | Close of (unit -> string)
    | Relay of string * (unit -> unit)
    | Custom

  let mk_simple s =
    let ret = Atomic.make s in
    fun () -> Atomic.exchange ret ""

  exception Reply of reply

  let simple_reply s = raise (Reply (Close (mk_simple s)))
  let reply s = raise (Reply (Close s))
  let relayed s release = raise (Reply (Relay (s, release)))
  let custom () = raise (Reply Custom)

  type http_handler =
    protocol:string ->
    meth:http_verb ->
    data:(float -> string) ->
    headers:(string * string) list ->
    query:(string * string) list ->
    query_string:string ->
    socket:socket ->
    string ->
    reply

  type route_path = [ `Literal of string | `Regexp of Lang.regexp ]

  type registration = {
    port : int;
    verb : http_verb;
    path : route_path;
    http_handler : http_handler;
    removed : bool Atomic.t;
  }

  let string_of_route_path = function
    | `Literal path -> path
    | `Regexp regexp -> Lang.descr_of_regexp regexp

  let same_route_path a b =
    match (a, b) with
      | `Literal a, `Literal b -> a = b
      | `Regexp a, `Regexp b -> Lang.descr_of_regexp a = Lang.descr_of_regexp b
      | _ -> false

  (** In dispatch order: the first match serves. *)
  type http_handlers = registration list Atomic.t

  type handler = { sources : sources; http : http_handlers }
  type listening = { socket : Unix.file_descr; port : int; icy : bool }

  (* The entry's accept task reads [listening] on every round; a byte written to
     [signal] makes it re-select and decide whether to release the port. *)
  type open_port = {
    handler : handler;
    transport : Http.transport;
    listening : listening list Atomic.t;
    signal : Unix.file_descr;
  }

  let opened_ports : (int, open_port) Concurrent_hashtbl.t =
    Concurrent_hashtbl.create 1

  (* Adding and removing sources and handlers is a read-modify-write on both
     [opened_ports] and the handler lists, neither of which is atomic on its
     own. Registration is rare enough that a single lock is fine; lookups on
     the request path are single reads and stay lock-free. *)
  let registration_lock = Mutex.create ()
  let find_handler = Concurrent_hashtbl.find opened_ports

  let find_source mount port =
    let sources = Atomic.get (find_handler port).handler.sources in
    let rec find = function
      | [] -> raise Not_found
      | (regex, handler) :: rest -> (
          let rex = regex.Lang_regexp.regexp in
          try
            let sub = Re.Pcre.exec ~rex mount in
            let names = Re.Pcre.names rex in
            let groups =
              Array.fold_left
                (fun acc name ->
                  try (name, Re.Pcre.get_named_substring rex name sub) :: acc
                  with Not_found -> acc)
                [] names
            in
            (handler, groups)
          with Not_found -> find rest)
    in
    find sources

  exception Assoc of string

  let assoc_uppercase x y =
    try
      List.iter
        (fun (l, v) ->
          if String.uppercase_ascii l = x then raise (Assoc v) else ())
        y;
      raise Not_found
    with Assoc s -> s

  exception Not_authenticated
  exception Unknown_codec
  exception Mount_taken

  let http_error_page code status msg =
    "HTTP/1.0 " ^ string_of_int code ^ " " ^ status
    ^ "\r\n\
       Content-Type: text/html\r\n\
       \r\n\
       <?xml version=\"1.0\" encoding=\"utf-8\"?>\n\
       <!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.1//EN\" \
       \"http://www.w3.org/TR/xhtml11/DTD/xhtml11.dtd\">\n\
       <html xmlns=\"http://www.w3.org/1999/xhtml\" \
       xml:lang=\"en\"><head><title>Liquidsoap source \
       harbor</title></head><body><p>" ^ msg ^ "</p></body></html>"

  let challenge_page code status msg =
    http_error_page code
      (status ^ "\r\nWWW-Authenticate: Basic realm=\"Liquidsoap harbor\"")
      msg

  let mount_taken_error () =
    simple_reply
      (challenge_page 403 "Mountpoint already taken" "Mountpoint in use")

  (* The error numbers are specified here:
     http://tools.ietf.org/html/rfc6455#section-7.4.1 *)
  let websocket_error n msg = Websocket.to_string (`Close (Some (n, msg)))

  (* Applies a login function, answering its refusal. *)
  let refusing auth_f args =
    try auth_f args
    with Refused refusal ->
      log#info "Returned %d: %s" refusal.Harbor_refusal.status refusal.reason;
      simple_reply (Harbor_refusal.reply ~protocol:"1.0" refusal)

  let parse_icy_request_line ~port h r =
    let { Liq_http.user = requested_user; password } =
      try Liq_http.parse_auth r
      with Not_found -> { Liq_http.user = ""; password = r }
    in
    let s, _ =
      try find_source "/" (port - 1)
      with Not_found ->
        log#info "ICY error: no / mountpoint";
        simple_reply "No / mountpoint\r\n\r\n"
    in
    (* Authentication can be blocking. *)
    Scheduler.reschedule ~priority:`Threaded ();
    let user, auth_f = s.login in
    let user = if requested_user = "" then user else requested_user in
    if
      refusing auth_f
        {
          socket = h.Io.socket;
          meth = "ICY";
          uri = "/";
          query = [];
          user;
          password;
          credentials = true;
          headers = [];
        }
    then (`Shout, "/", `Icy)
    else (
      log#info "ICY error: invalid password";
      simple_reply "Invalid password\r\n\r\n")

  exception Protocol_not_supported of string

  let read_head ~request h marker =
    Io.read ~timeout:conf_timeout#get ~deadline:request.deadline
      ~max_size:conf_max_header_size#get ~priority:`Non_blocking h marker

  let ans_505 () =
    simple_reply
      "HTTP/1.0 505 HTTP Version Not Supported\r\nContent-Length: 0\r\n\r\n"

  let parse_http_request_line r =
    try
      let data = Re.Pcre.split ~rex:(Re.Pcre.regexp "[ \t]+") r in
      let protocol = verb_or_source_of_string (List.nth data 0) in
      ( protocol,
        List.nth data 1,
        match String.uppercase_ascii (List.nth data 2) with
          | "HTTP/1.0" -> `Http_10
          | "HTTP/1.1" -> `Http_11
          | "ICE/1.0" -> `Ice_10
          | _ when protocol = `Source -> `Xaudiocast_uri (List.nth data 2)
          | s -> raise (Protocol_not_supported s) )
    with
      | Protocol_not_supported p ->
          log#info "Protocol not supported for request %s: %s" (redact_uri r) p;
          ans_505 ()
      | e ->
          log#info "Invalid request line %s: %s" (redact_request_line r)
            (Printexc.to_string e);
          simple_reply "HTTP 500 Invalid request\r\n\r\n"

  let parse_headers headers =
    let split_header h l =
      try
        let rex = Re.Pcre.regexp "([^:\\r\\n]+):\\s*([^\\r\\n]+)" in
        let sub = Re.Pcre.exec ~rex h in
        (Re.Pcre.get_substring sub 1, Re.Pcre.get_substring sub 2) :: l
      with Not_found -> l
    in
    let headers = List.fold_right split_header headers [] in
    List.iter
      (fun header ->
        let h, v = redact_field header in
        log#info "Header: %s, value: %s." h v)
      headers;
    headers

  let auth_check ~auth_f ({ user; password; _ } as args) =
    (* OK *)
    if conf_pass_verbose#get then
      log#info "Requested username: %s, password: %s." user password
    else ();
    try
      if not (auth_f args) then raise Not_authenticated else ();
      log#info "Client logged in.";
      ()
    with Refused refusal ->
      log#info "Returned %d: %s" refusal.status refusal.reason;
      simple_reply (Harbor_refusal.reply ~protocol:"1.0" refusal)

  let lowercase_headers headers =
    List.map (fun (name, value) -> (String.lowercase_ascii name, value)) headers

  let http_auth_check ?query ~meth ~uri ~login socket headers =
    (* 401 error model *)
    let http_reply s = simple_reply (challenge_page 401 "Unauthorized" s) in
    let valid_user, auth_f = login in
    try
      let credentials, user, pass =
        try
          (* HTTP authentication *)
          let auth = assoc_uppercase "AUTHORIZATION" headers in
          let data = Re.Pcre.split ~rex:(Re.Pcre.regexp "[ \t]+") auth in
          match data with
            | "Basic" :: x :: _ ->
                let { Liq_http.user; password } =
                  Liq_http.parse_auth (Lang_string.decode64 x)
                in
                (true, user, password)
            | _ -> raise Not_found
        with Not_found -> (
          match query with
            | Some query ->
                (* ICY updates are done with
                         * password sent in GET args
                         * and user being valid_user
                         * or user, if given. *)
                let user =
                  try List.assoc "user" query with Not_found -> valid_user
                in
                (true, user, List.assoc "pass" query)
            | _ -> (false, "", ""))
      in
      auth_check ~auth_f
        {
          socket;
          meth;
          uri;
          query = Option.value ~default:[] query;
          user;
          password = pass;
          credentials;
          headers = lowercase_headers headers;
        }
    with
      | Not_authenticated ->
          log#info "Returned 401: wrong auth.";
          http_reply "Wrong Authentication data"
      | Not_found ->
          log#info "Returned 401: bad authentication.";
          http_reply "No login / password supplied."

  let exec_http_auth_check ?args ~meth ~uri ~login h headers =
    let query =
      Option.map
        (fun query ->
          Hashtbl.fold (fun lbl k query -> (lbl, k) :: query) query [])
        args
    in
    Scheduler.reschedule ~priority:`Threaded ();
    http_auth_check ?query ~meth ~uri ~login h.Io.socket headers

  (* [buffered] reports bytes a relay reader holds on top of the socket. *)
  let socket_with_remaining ?(buffered = fun () -> false) h =
    let rem_data = h.Io.data in
    let rem_len = String.length rem_data in
    let rem_ofs = Atomic.make 0 in
    let socket = h.Io.socket in
    object (self)
      method typ = socket#typ
      method transport = socket#transport
      method file_descr = socket#file_descr

      method pending =
        buffered () || Atomic.get rem_ofs < rem_len || socket#pending

      method write = socket#write
      method non_blocking = socket#non_blocking
      method close = socket#close
      method closed = socket#closed

      method wait_for ?log event timeout =
        Http.wait_for ?log ~pending:self#pending self#file_descr event timeout

      method read buf dst_ofs len =
        if Atomic.get rem_ofs < rem_len then (
          let src_ofs = Atomic.get rem_ofs in
          let len = min (rem_len - src_ofs) len in
          Bytes.blit_string rem_data src_ofs buf dst_ofs len;
          Atomic.set rem_ofs (src_ofs + len);
          len)
        else socket#read buf dst_ofs len
    end

  (* We do not implement anything with this handler for now. *)
  let handle_asterisk_options_request ~hprotocol:_ ~headers:_ _ =
    log#info "Returned 405: Method Not Allowed";
    simple_reply
      "HTTP/1.0 405 Method Not Allowed\r\n\
       Allow: OPTIONS, GET, POST, PUT\r\n\
       \r\n"

  let handle_source_request ~port ~request ~auth ~smethod hprotocol h uri
      headers =
    (* ICY request are on port+1 *)
    let source_port = if smethod = `Shout then port - 1 else port in
    let s, groups =
      try find_source uri source_port
      with Not_found ->
        log#info "Request failed: no mountpoint '%s'!" (redact_uri uri);
        simple_reply
          (http_error_page 404 "Not found" "This mountpoint isn't available.")
    in
    let () =
      if
        (* ICY and Xaudiocast auth check was done before.. *)
        not auth
      then
        exec_http_auth_check
          ~meth:
            (match smethod with
              | `Put -> "PUT"
              | `Post -> "POST"
              | `Source -> "SOURCE"
              | `Xaudiocast -> "SOURCE"
              | `Shout -> "ICY")
          ~uri ~login:s.login h headers
      else ()
    in
    try
      let sproto =
        match (smethod : source_type) with
          | `Shout -> "ICY"
          | `Source -> "SOURCE"
          | `Put -> "PUT (source)"
          | `Post -> "POST (source)"
          | `Xaudiocast -> "X-AUDIOCAST"
      in
      log#info "%s request on %s." sproto (redact_uri uri);
      let stype =
        try assoc_uppercase "CONTENT-TYPE" headers with
          | Not_found when smethod = `Shout || smethod = `Xaudiocast ->
              "audio/mpeg"
          | Not_found ->
              log#info "Returned 400: no Content-Type";
              simple_reply
                "HTTP/1.0 400 Bad Request\r\nContent-Length: 0\r\n\r\n"
      in
      let chunked =
        try assoc_uppercase "TRANSFER-ENCODING" headers = "chunked"
        with Not_found -> false
      in
      let chunk = Strings.Mutable.create () in
      let read =
        if chunked then (
          let read connection b ofs len =
            if Strings.Mutable.is_empty chunk then (
              let s, len =
                Http.read_chunked ~timeout:conf_timeout#get connection
              in
              Strings.Mutable.add_substring chunk s 0 len);
            Strings.Mutable.take chunk b ofs len
          in
          Some read)
        else None
      in
      let socket =
        socket_with_remaining
          ~buffered:(fun () -> not (Strings.Mutable.is_empty chunk))
          h
      in
      let reply =
        match hprotocol with
          | `Icy -> "ICY 200 OK\r\n\r\n"
          | `Ice_10 | `Http_10 -> "HTTP/1.0 200 OK\r\n\r\n"
          | `Http_11 -> "HTTP/1.1 200 OK\r\n\r\n"
          | `Xaudiocast_uri _ -> "OK\r\n"
          | `Websocket -> ans_505 ()
      in
      let release = s.relay { stype; headers; read; groups; uri; socket } in
      Atomic.set request.handed_over true;
      log#info "Adding source on mountpoint %S with type %S." (redact_uri uri)
        stype;
      log#debug "Relaying %s." (string_of_protocol hprotocol);
      relayed reply release
    with
      | Mount_taken ->
          log#info "Returned 403: Mount taken";
          mount_taken_error ()
      | Not_found ->
          log#info "Returned 404 for '%s'." (redact_uri uri);
          simple_reply
            (http_error_page 404 "Not found" "This mountpoint isn't available.")
      | Unknown_codec ->
          log#info "Returned 501: unknown audio codec";
          simple_reply
            (http_error_page 501 "Not Implemented"
               "This stream's format is not recognized.")
      | Reply _ as e -> raise e
      | e ->
          let bt = Printexc.get_backtrace () in
          Utils.log_exception ~log ~bt
            (Printf.sprintf "Returned 500 for '%s': %s" (redact_uri uri)
               (Printexc.to_string e));
          simple_reply
            (http_error_page 500 "Internal Server Error"
               "The server could not handle your request.")

  exception Websocket_closed

  (* Close codes of the webcast protocol:
     https://github.com/webcast/webcast.js/blob/main/SPECS.md *)
  let webcast_protocol_error = 4400
  let webcast_unauthorized = 4401
  let webcast_unknown_mount = 4404
  let webcast_mount_taken = 4409

  (* The websocket hello carries the credentials, so it is read within the
     request's bounds: past its deadline or its size limit, a read fails. *)
  let hello_socket ~request (socket : Http.socket) : Http.socket =
    let max_size = conf_max_header_size#get in
    let received = ref 0 in
    let refuse reason =
      log#info "Refusing websocket hello: %s." reason;
      failwith reason
    in
    object
      method typ = socket#typ
      method transport = socket#transport
      method file_descr = socket#file_descr
      method wait_for = socket#wait_for
      method pending = socket#pending
      method non_blocking = socket#non_blocking
      method write = socket#write
      method closed = socket#closed
      method close = socket#close

      method read buf ofs len =
        let remaining = request.deadline -. Unix.gettimeofday () in
        (try socket#wait_for `Read (Float.max 0. remaining)
         with Tutils.Timeout _ -> refuse "timeout");
        let n = socket#read buf ofs len in
        received := !received + n;
        if !received > max_size then refuse "too large";
        n
    end

  let handle_websocket_request ~port ~request h mount headers =
    let string_value = function `String s -> Some s | _ -> None in
    let string_field name data =
      Option.bind (List.assoc_opt name data) string_value
    in
    let extract_packet s =
      let json =
        match Json.from_string s with
          | `Assoc json -> json
          | _ -> raise Not_found
      in
      let packet_type =
        match List.assoc "type" json with
          | `String s -> s
          | _ -> raise Not_found
      in
      let data =
        match List.assoc_opt "data" json with
          | Some (`Assoc data) -> data
          | _ -> []
      in
      (packet_type, data)
    in
    let websocket_read = Websocket.read () in
    let read_hello s =
      let invalid () =
        simple_reply (websocket_error webcast_protocol_error "Invalid hello.")
      in
      let hello =
        try
          match websocket_read s with
            | `Text s -> (
                if log#active 5 then
                  log#debug "Hello packet: %s" (redact_json_string s);
                match extract_packet s with
                  | "hello", data -> Some data
                  | _ -> None)
            | _ -> None
        with _ -> None
      in
      match hello with
        | None -> invalid ()
        | Some data -> (
            match
              ( string_field "mime" data,
                string_field "user" data,
                string_field "password" data )
            with
              | None, _, _ -> invalid ()
              | Some mime, Some user, Some password ->
                  (mime, mount, user, password)
              | Some _, _, _ ->
                  simple_reply
                    (websocket_error webcast_unauthorized
                       "Authentication required."))
    in
    let () =
      Io.write ?timeout:(Some conf_timeout#get) ~priority:`Non_blocking h
        (Bytes.of_string (Websocket.upgrade headers))
    in
    let binary_data = Strings.Mutable.create () in
    let socket =
      socket_with_remaining
        ~buffered:(fun () -> not (Strings.Mutable.is_empty binary_data))
        h
    in
    let stype, huri, user, password =
      Scheduler.reschedule ~priority:`Threaded ();
      read_hello (hello_socket ~request socket)
    in
    log#info "Mime type: %s" stype;
    log#info "Mount point: %s" (redact_uri huri);
    let source, groups =
      try find_source huri port
      with Not_found ->
        log#info "Request failed: no mountpoint '%s'!" (redact_uri huri);
        simple_reply
          (websocket_error webcast_unknown_mount
             "This mountpoint isn't available.")
    in
    let _, auth_f = source.login in
    let () =
      try
        auth_check ~auth_f
          {
            socket = h.Io.socket;
            meth = "WEBSOCKET";
            uri = huri;
            query = [];
            user;
            password;
            credentials = true;
            headers = lowercase_headers headers;
          }
      with Not_authenticated ->
        log#info "Authentication failed!";
        simple_reply
          (websocket_error webcast_unauthorized "Authentication failed.")
    in
    let close socket reason =
      (try Websocket.write socket (`Close reason) with _ -> ());
      raise Websocket_closed
    in
    let read_socket socket =
      match websocket_read socket with
        | `Binary buf -> Strings.Mutable.add binary_data buf
        | `Text s -> (
            match extract_packet s with
              | "metadata", data ->
                  log#debug "Metadata packet: %s" s;
                  (* Values other than strings are ignored, as the protocol
                     allows. *)
                  let m =
                    List.filter_map
                      (fun (label, value) ->
                        Option.map (fun v -> (label, v)) (string_value value))
                      data
                  in
                  source.encode_metadata ~mount (Frame.Metadata.from_list m);
                  raise Retry
              | "hello", _ ->
                  close socket
                    (Some (webcast_protocol_error, "Repeated hello."))
              | _ -> raise Retry
              | exception _ ->
                  close socket
                    (Some (webcast_protocol_error, "Invalid message.")))
        | `Ping data ->
            Websocket.write socket (`Pong data);
            raise Retry
        | `Close reason ->
            (* RFC 6455 requires echoing the close frame. *)
            close socket (Option.map (fun (code, _) -> (code, "")) reason)
        | `Pong _ -> raise Retry
    in
    let read socket buf ofs len =
      if Strings.Mutable.is_empty binary_data then read_socket socket;
      Strings.Mutable.take binary_data buf ofs len
    in
    let release =
      try
        let release =
          source.relay
            { uri = huri; groups; stype; headers; read = Some read; socket }
        in
        Atomic.set request.handed_over true;
        release
      with Mount_taken ->
        log#info "Request failed: mountpoint '%s' is in use." (redact_uri huri);
        simple_reply
          (websocket_error webcast_mount_taken "Mount already in use.")
    in
    relayed "" release

  exception Handled of (http_verb * (string * string) list * http_handler)

  let ans_404 uri =
    log#info "Returned 404 for '%s'." (redact_uri uri);
    simple_reply (http_error_page 404 "Not found" "This page isn't available.")

  let ans_500 uri =
    log#info "Returned 500 for '%s'." (redact_uri uri);
    simple_reply
      (http_error_page 500 "Internal Server Error"
         "There was an error processing your request.")

  let ans_400 ~uri s =
    log#info "Returned 400 for '%s': %s." (redact_uri uri) s;
    simple_reply (http_error_page 400 "Bad Request" s)

  let ans_413 ~uri =
    log#info "Returned 413 for '%s': body larger than %d bytes."
      (redact_uri uri) conf_max_admin_body_size#get;
    simple_reply (http_error_page 413 "Content Too Large" "Request too large.")

  let admin ~icy ~port ~uri ~request ~headers ~args h =
    let mode =
      try Hashtbl.find args "mode"
      with Not_found -> ans_400 ~uri "unrecognised command"
    in
    let len =
      try int_of_string (assoc_uppercase "CONTENT-LENGTH" headers) with _ -> 0
    in
    let data =
      if len > conf_max_admin_body_size#get then ans_413 ~uri
      else if len > 0 then
        Io.read ~timeout:conf_timeout#get ~deadline:request.deadline
          ~priority:`Non_blocking h (Io.Length len)
      else ""
    in
    (try
       if
         assoc_uppercase "CONTENT-TYPE" headers
         = "application/x-www-form-urlencoded"
       then Hashtbl.iter (Hashtbl.replace args) (Http.args_split data)
     with Not_found -> ());
    match mode with
      | "updinfo" ->
          let mount = try Hashtbl.find args "mount" with Not_found -> "/" in
          log#info "Request to update metadata for mount %s on port %i" mount
            port;
          let s, _ =
            try find_source mount port
            with Not_found -> ans_400 ~uri "Source is not available"
          in
          let () =
            exec_http_auth_check ~args ~meth:"GET" ~uri ~login:s.login h headers
          in
          let () =
            match s.get_mime_type ~mount with
              | None ->
                  log#critical
                    "No mime-type found for source at %s, this should not \
                     happen!"
                    (redact_uri uri);
                  simple_reply
                    (http_error_page 500 "Internal Server Error"
                       "Internal Server Error")
              | Some f when List.mem f conf_icy_metadata#get -> ()
              | Some f ->
                  log#info
                    "Returned 405 for '%s': Source format %s does not support \
                     ICY metadata update"
                    (redact_uri uri) f;
                  simple_reply
                    (http_error_page 405 "Method Not Allowed"
                       "Method Not Allowed")
          in
          Hashtbl.remove args "mount";
          Hashtbl.remove args "mode";
          let in_enc =
            try
              let enc = Charset.of_string (Hashtbl.find args "charset") in
              Hashtbl.remove args "charset";
              Some enc
            with Not_found ->
              (if icy then s.icy_charset else s.meta_charset)
              |> Option.map Charset.of_string
          in
          (* Recode tags.. *)
          let g x = Charset.convert ?source:in_enc x in
          let f x y m =
            let add, x =
              match x with
                | "song" when not conf_map_song_metadata#get -> (true, "song")
                | "song" ->
                    ( not (Hashtbl.mem args "title" || Hashtbl.mem args "artist"),
                      "title" )
                | "url" -> (true, "metadata_url")
                | _ -> (true, x)
            in
            if add then Frame.Metadata.add (g x) (g y) m else m
          in
          let args = Hashtbl.fold f args Frame.Metadata.empty in
          s.encode_metadata ~mount args;
          simple_reply
            (Printf.sprintf
               "HTTP/1.0 200 OK\r\n\r\nUpdated metadatas for mount %s" mount)
      | _ -> ans_500 uri

  let handle_http_request ~hmethod ~hprotocol ~port ~request h uri headers =
    let rex = Re.Pcre.regexp "^([^?]+)\\?(.+)$" in
    let base_uri, query_string =
      try
        let sub = Re.Pcre.exec ~rex uri in
        (Re.Pcre.get_substring sub 1, Re.Pcre.get_substring sub 2)
      with Not_found -> (uri, "")
    in
    let protocol_name = protocol_name h in
    let smethod = string_of_verb hmethod in
    log#info "%s request on %s (protocol: %s)." smethod (redact_uri base_uri)
      protocol_name;
    let args = Http.args_split query_string in
    Hashtbl.iter
      (fun key value ->
        let key, value = redact_field (key, value) in
        log#info "Arg: %s, value: %s (protocol: %s)." key value protocol_name)
      args;

    (* First, try with a registered handler. *)
    let { handler; _ } =
      (* Closing a port removes it while requests can still be in flight, and
         this lookup is lock-free by design. *)
        match Concurrent_hashtbl.find_opt opened_ports port with
        | Some p -> p
        | None -> ans_404 base_uri
    in
    let f { verb; path; http_handler = handler; _ } =
      let groups =
        if (verb :> verb) <> hmethod then None
        else (
          match path with
            | `Literal p -> if p = base_uri then Some [] else None
            | `Regexp regex -> (
                let rex = regex.Lang_regexp.regexp in
                match Re.Pcre.exec ~rex base_uri with
                  | exception _ -> None
                  | sub ->
                      Some
                        (List.fold_left
                           (fun groups name ->
                             try
                               (name, Re.Pcre.get_named_substring rex name sub)
                               :: groups
                             with Not_found -> groups)
                           []
                           (Array.to_list (Re.Pcre.names rex)))))
      in
      match groups with
        | None -> ()
        | Some groups ->
            log#info "Found handler '%s %s' on port %d%s." smethod
              (string_of_route_path path)
              port
              (match groups with
                | [] -> ""
                | groups ->
                    Printf.sprintf " with matches: %s"
                      (String.concat ", "
                         (List.map
                            (fun (lbl, v) -> [%string "%{lbl}: %{v}"])
                            groups)));
            raise (Handled (verb, groups, handler))
    in
    try
      (* A literal route beats a regexp route, whatever the registration
         order. *)
      let literal, regexp =
        List.partition
          (fun { path; _ } -> match path with `Literal _ -> true | _ -> false)
          (Atomic.get handler.http)
      in
      List.iter f literal;
      List.iter f regexp;

      (* Otherwise, try with a standard handler. *)
      let is_admin s = try String.sub s 0 6 = "/admin" with _ -> false in
      match base_uri with
        (* Icecast *)
        | "/admin/metadata" ->
            admin ~icy:false ~port ~uri ~request ~headers ~args h
        (* Shoutcast *)
        | "/admin.cgi" -> admin ~icy:true ~port ~uri ~request ~headers ~args h
        | s when is_admin s -> ans_400 ~uri "unrecognised command"
        | _ -> ans_404 uri
    with
      | Handled (meth, groups, handler) ->
          let protocol =
            match hprotocol with
              | `Http_10 -> "1.0"
              | `Http_11 -> "1.1"
              | _ -> ans_505 ()
          in
          let query =
            groups @ Hashtbl.fold (fun lbl k query -> (lbl, k) :: query) args []
          in
          let headers =
            List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers
          in
          let content_type =
            try Some (assoc_uppercase "CONTENT-TYPE" headers) with _ -> None
          in
          let content_length =
            try Some (int_of_string (assoc_uppercase "CONTENT-LENGTH" headers))
            with _ -> None
          in
          let transfer_encoding =
            try Some (assoc_uppercase "TRANSFER-ENCODING" headers)
            with _ -> None
          in
          let socket = socket_with_remaining h in
          request.release_slot ();
          let data =
            match (content_type, content_length, transfer_encoding) with
              | _, Some len, _ when len > 0 ->
                  let buflen = min len 4096 in
                  let len = Atomic.make len in
                  fun timeout ->
                    let ret =
                      Http.read ~timeout socket (min (Atomic.get len) buflen)
                    in
                    Atomic.set len (Atomic.get len - String.length ret);
                    ret
              | _, _, Some "chunked" ->
                  fun timeout -> fst (Http.read_chunked ~timeout socket)
              | _ -> fun _ -> ""
          in
          Scheduler.reschedule ~priority:`Threaded ();
          handler ~protocol ~meth ~headers ~data ~socket ~query ~query_string
            base_uri
      | Reply _ as e -> raise e
      | e ->
          let bt = Printexc.get_backtrace () in
          Utils.log_exception ~log ~bt
            (Printf.sprintf "%s request on uri '%s' with protocol %s failed: %s"
               smethod (redact_uri uri) protocol_name (Printexc.to_string e));
          ans_500 uri

  let handle_client ~port ~icy ~request h =
    let s =
      read_head ~request h
        (match icy with
          | true -> Io.Split "[\r]?\n"
          | false -> Io.Split "[\r]?\n[\r]?\n")
    in
    let lines = Re.Pcre.split ~rex:(Re.Pcre.regexp "[\r]?\n") s in
    let hmethod, huri, hprotocol =
      let s = List.hd lines in
      if icy then parse_icy_request_line ~port h s
      else parse_http_request_line s
    in
    log#info "Method: %s, uri: %s, protocol: %s"
      (string_of_any_verb hmethod)
      (match hprotocol with
        | `Xaudiocast_uri _ -> redact_secret huri
        | _ -> redact_uri huri)
      (string_of_protocol hprotocol);
    let headers = parse_headers (List.tl lines) in
    let hprotocol =
      try
        if hmethod = `Get && assoc_uppercase "UPGRADE" headers <> "websocket"
        then raise Exit
        else ();
        if assoc_uppercase "SEC-WEBSOCKET-PROTOCOL" headers <> "webcast" then
          raise Exit
        else ();
        `Websocket
      with _ -> hprotocol
    in
    let is_source =
      try
        ignore (find_source huri port);
        true
      with Not_found -> false
    in
    let handle_source smethod =
      let auth, huri, smethod =
        (* X-audiocast sends lines of the form:
           [SOURCE password path] *)
          match hprotocol with
          | `Xaudiocast_uri uri ->
              let password = huri in
              (* We check authentication here *)
              let s, _ =
                try find_source uri port
                with Not_found ->
                  log#info "Request failed: no mountpoint '%s'!"
                    (redact_uri uri);
                  simple_reply
                    (http_error_page 404 "Not found"
                       "This mountpoint isn't available.")
              in
              (* Authentication can be blocking. ICY = true means that
                 authentication has already happened. *)
              Scheduler.reschedule ~priority:`Threaded ();
              let valid_user, auth_f = s.login in
              if
                not
                  (refusing auth_f
                     {
                       socket = h.Io.socket;
                       meth = "SOURCE";
                       uri;
                       query = [];
                       user = valid_user;
                       password;
                       credentials = true;
                       headers = lowercase_headers headers;
                     })
              then simple_reply "Invalid password!"
              else (true, uri, `Xaudiocast)
          | _ -> (false, huri, smethod)
      in
      handle_source_request ~port ~request ~auth ~smethod hprotocol h huri
        headers
    in
    match hmethod with
      | `Put when is_source -> handle_source `Put
      | `Post when is_source -> handle_source `Post
      | `Source when not icy -> handle_source `Source
      | `Get when hprotocol = `Websocket ->
          handle_websocket_request ~port ~request h huri headers
      | `Options when huri = "*" ->
          handle_asterisk_options_request ~hprotocol ~headers h
      | (`Get | `Post | `Put | `Delete | `Options | `Head) when not icy ->
          handle_http_request ~hmethod ~hprotocol ~port ~request h huri headers
      | `Shout when icy ->
          let () =
            Io.write ?timeout:(Some conf_timeout#get) ~priority:`Non_blocking h
              (Bytes.of_string "OK2\r\nicy-caps:11\r\n\r\n")
          in
          (* The ICY password line was authenticated, which may have taken
             most of the first deadline. *)
          let request =
            {
              request with
              deadline = Unix.gettimeofday () +. conf_header_timeout#get;
            }
          in
          let s = read_head ~request h (Io.Split "[\r]?\n[\r]?\n") in
          let lines = Re.Pcre.split ~rex:(Re.Pcre.regexp "[\r]?\n") s in
          let headers = parse_headers lines in
          handle_source_request ~port ~request ~auth:true ~smethod:`Shout
            hprotocol h huri headers
      | _ ->
          log#info "Returned 501: not implemented";
          simple_reply
            (http_error_page 501 "Not Implemented"
               "The server did not understand your request.")

  (* {1 The server} *)
  (* Open a port and listen to it. *)
  let is_empty handler =
    Atomic.get handler.sources = [] && Atomic.get handler.http = []

  (* Called by a port's accept task under [registration_lock] when asked to
     close: a registration made since the request keeps the port open. *)
  let release_port ~handler ~base_port =
    match Concurrent_hashtbl.find_opt opened_ports base_port with
      | Some p when p.handler == handler ->
          if is_empty handler then (
            Concurrent_hashtbl.remove opened_ports base_port;
            true)
          else false
      | _ -> true

  let close_listening listening =
    List.iter
      (fun { socket; _ } -> try Unix.close socket with _ -> ())
      listening

  let signal fd =
    try ignore (Unix_utils.write fd (Bytes.of_string " ") 0 1) with _ -> ()

  let log_failure ~ip = function
    | Io.Io_error -> log#info "Client %s disconnected" ip
    | Io.Timeout -> log#info "Timeout while communicating with client %s." ip
    | Io.Too_large ->
        log#info "Request from client %s is larger than %d bytes." ip
          conf_max_header_size#get
    | Io.Unix (c, p, m, bt) ->
        Utils.log_exception ~log
          ~bt:(Printexc.raw_backtrace_to_string bt)
          (Printf.sprintf "Unix error: %s"
             (Printexc.to_string (Unix.Unix_error (c, p, m))))
    | Io.Unknown (exn, bt) ->
        Utils.log_exception ~log
          ~bt:(Printexc.raw_backtrace_to_string bt)
          (Printf.sprintf "Unknown error: %s" (Printexc.to_string exn))

  (* ICY clients get these HTTP replies too. *)
  let failure_reply = function
    | Io.Timeout ->
        Close
          (mk_simple
             (http_error_page 408 "Request Time-out"
                "The server timed out waiting for the request."))
    | Io.Too_large ->
        Close
          (mk_simple
             (http_error_page 431 "Request Header Fields Too Large"
                "Request header too large."))
    | _ -> Close (mk_simple "")

  let on_error ~ip e =
    log_failure ~ip e;
    failure_reply e

  let send_reply ~ip h r =
    let socket = h.Io.socket in
    let close () = try close socket with _ -> () in
    let write s =
      Io.write ~timeout:conf_timeout#get ~priority:`Non_blocking h
        (Bytes.of_string s)
    in
    try
      match r with
        | Custom -> ()
        | Relay (s, release) ->
            (* The relaying source owns the socket: a failed reply is its
               to handle, and closing it here would free it under it. *)
            (try write s with Io.Error e -> ignore (on_error ~ip e));
            release ()
        | Close fn ->
            (* A reply is sent in as many chunks as [fn] hands over, and
               an empty one ends it. *)
            let rec flush () =
              match fn () with
                | "" -> close ()
                | s ->
                    write s;
                    flush ()
            in
            flush ()
    with Io.Error e ->
      ignore (on_error ~ip e);
      close ()

  (* The handshake waits for [fd] as fast work, so that its deadline fires
     whatever else the scheduler runs, and runs each step as blocking work: its
     cryptography is too long for the fast class, must not rank above clocks,
     and must not wait for a threaded slot.

     On failure, the transport has closed [fd]. *)
  let handshake ~server ~ip ~request fd =
    let check_deadline () =
      if Unix.gettimeofday () >= request.deadline then
        raise (Io.Error Io.Timeout)
    in
    let wait direction =
      let ready =
        match direction with `Read -> `Read fd | `Write -> `Write fd
      in
      let timeout =
        `Delay (Float.max 0. (request.deadline -. Unix.gettimeofday ()))
      in
      let fired =
        Duppy.await ~priority:`Non_blocking Scheduler.raw [ready; timeout]
      in
      if List.mem timeout fired then raise (Io.Error Io.Timeout);
      Scheduler.reschedule ~priority:`Blocking ();
      check_deadline ()
    in
    match Unix.setsockopt fd Unix.TCP_NODELAY true with
      | exception exn ->
          log#info "Client %s disconnected: %s" ip (Printexc.to_string exn);
          Unix.close fd;
          None
      | () -> (
          try Some (server#handshake ~wait fd) with
            | Out_of_memory as exn ->
                Printexc.raise_with_backtrace exn
                  (Printexc.get_raw_backtrace ())
            | Io.Error Io.Timeout ->
                log#info "Timeout during the handshake with client %s." ip;
                None
            | exn ->
                log#info "Handshake with client %s failed: %s" ip
                  (Printexc.to_string exn);
                None)

  (* A misbehaving peer ends in [Reply] or [Io.Error]: anything else raised
     while serving a client is a bug, contained to its connection.

     Script error handlers get it first, as for any scheduler task. *)
  let contained ~ip fn =
    try Some (fn ()) with
      | Out_of_memory as exn ->
          Printexc.raise_with_backtrace exn (Printexc.get_raw_backtrace ())
      | exn ->
          let bt =
            Printexc.raw_backtrace_to_string (Printexc.get_raw_backtrace ())
          in
          if not (Tutils.error_handler ~bt exn) then
            Utils.log_exception ~log ~bt
              (Printf.sprintf "Unexpected error while serving client %s: %s" ip
                 (Printexc.to_string exn));
          None

  let serve_client ~server ~port ~icy ~ip ~release_slot fd =
    log#info "New client on port %i: %s" port ip;
    let request =
      {
        deadline = Unix.gettimeofday () +. conf_header_timeout#get;
        release_slot;
        handed_over = Atomic.make false;
      }
    in
    Scheduler.run (fun () ->
        match handshake ~server ~ip ~request fd with
          | None -> release_slot ()
          | Some socket -> (
              let h = Io.handle Scheduler.raw socket in
              let close () = try close socket with _ -> () in
              let reply =
                contained ~ip (fun () ->
                    Fun.protect ~finally:release_slot (fun () ->
                        try handle_client ~port ~icy ~request h with
                          | Reply r -> r
                          | Io.Error e -> on_error ~ip e))
              in
              match reply with
                | None -> if not (Atomic.get request.handed_over) then close ()
                | Some reply -> (
                    (* A relayed or custom reply has handed the socket over. *)
                      match
                        (contained ~ip (fun () -> send_reply ~ip h reply), reply)
                      with
                      | None, Close _ -> close ()
                      | _ -> ())))

  (* Takes one of the [reading] slots of a port, if one is free, and returns
     the function that gives it back once. *)
  let take_slot reading =
    if Atomic.fetch_and_add reading 1 < conf_harbor_max_conn#get then (
      let released = Atomic.make false in
      Some
        (fun () ->
          if not (Atomic.exchange released true) then Atomic.decr reading))
    else (
      Atomic.decr reading;
      None)

  (* Logs connections refused at a port's cap at most once a second, with how
     many were refused since. Only the port's accept task calls it. *)
  let log_refusal ~refusals ~port =
    let now = Unix.gettimeofday () in
    refusals.count <- refusals.count + 1;
    if now -. refusals.last_logged >= 1. then (
      log#important
        "Port %i is saturated: %d requests already being read \
         (settings.harbor.max_connections); %d new connection(s) closed."
        port conf_harbor_max_conn#get refusals.count;
      refusals.last_logged <- now;
      refusals.count <- 0)

  let accept_clients ~transport ~handler ~base_port listening =
    let server = transport#server in
    let reading = Atomic.make 0 in
    let refusals = { last_logged = neg_infinity; count = 0 } in
    let process_client { socket = sock; port; icy } =
      try
        let fd, caller = Http.accept ~timeout:conf_accept_timeout#get sock in
        let ip = Utils.name_of_sockaddr ~rev_dns:conf_revdns#get caller in
        match take_slot reading with
          | Some release_slot -> (
              try serve_client ~server ~port ~icy ~ip ~release_slot fd
              with exn ->
                release_slot ();
                raise exn)
          | None ->
              log#info "Closing new client on port %i (%s): port saturated."
                port ip;
              log_refusal ~refusals ~port;
              Unix.close fd
      with e ->
        let bt = Printexc.get_backtrace () in
        Utils.log_exception ~log ~bt
          (Printf.sprintf "Failed to accept new client: %s"
             (Printexc.to_string e))
    in
    (* A socket pair rather than a pipe: on Windows, a single non-socket fd in
       the scheduler forces [Unix.select] into its worker-thread emulation for
       every call, which leaks native memory (see #5245). With sockets only,
       select uses the plain winsock fast path. *)
    let in_s, out_s = Unix_utils.socketpair ~cloexec:true () in
    let release () =
      (try ignore (Unix.read in_s (Bytes.create 64) 0 64) with _ -> ());
      Mutex.protect registration_lock (fun () ->
          let released = release_port ~handler ~base_port in
          if released then (
            log#important "Nothing more on port %i: closing sockets." base_port;
            close_listening (Atomic.get listening);
            (try Unix.close in_s with _ -> ());
            try Unix.close out_s with _ -> ());
          released)
    in
    let rec incoming e =
      if List.mem (`Read in_s) e && release () then []
      else (
        List.iter
          (fun l -> if List.mem (`Read l.socket) e then process_client l)
          (Atomic.get listening);
        [task ()])
    and task () =
      {
        Task.priority = `Non_blocking;
        events =
          `Read in_s
          :: List.map (fun { socket; _ } -> `Read socket) (Atomic.get listening);
        handler = incoming;
      }
    in
    Task.add (task ());
    out_s

  let listen ~icy port =
    log#info "Opening port %d with icy = %b" port icy;
    let max_conn = conf_harbor_max_conn#get in
    let open_socket bind_addr =
      let bind_addr_inet = Unix.inet_addr_of_string bind_addr in
      let bind_addr = Unix.ADDR_INET (bind_addr_inet, port) in
      let domain = Unix.domain_of_sockaddr bind_addr in
      let sock = Unix.socket ~cloexec:true domain Unix.SOCK_STREAM 0 in
      (* Set TCP_NODELAY on the socket *)
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.setsockopt sock Unix.TCP_NODELAY true;
      (try
         Unix.bind sock bind_addr;
         Unix.listen sock max_conn
       with exn ->
         Unix.close sock;
         raise exn);
      sock
    in
    let bind_addrs =
      List.fold_left
        (fun cur bind_addr -> if bind_addr <> "" then bind_addr :: cur else cur)
        [] conf_harbor_bind_addrs#get
    in
    List.fold_left
      (fun opened bind_addr ->
        match open_socket bind_addr with
          | socket -> { socket; port; icy } :: opened
          | exception exn ->
              close_listening opened;
              raise exn)
      [] bind_addrs

  (* This, contrary to the find_xx functions
     creates the handlers when they are missing. *)
  let get_handler ~pos ~transport ~icy port =
    match Concurrent_hashtbl.find_opt opened_ports port with
      | Some { handler; listening; signal = wake; transport = t } ->
          if transport#name <> t#name then
            Lang.raise_error ~pos
              ~message:"Port is already opened with a different transport"
              "http";
          if icy && not (List.exists (fun l -> l.icy) (Atomic.get listening))
          then (
            Atomic.set listening (Atomic.get listening @ listen ~icy (port + 1));
            signal wake);
          handler
      | None ->
          let handler = { sources = Atomic.make []; http = Atomic.make [] } in
          let listening = listen ~icy:false port in
          let listening =
            if icy then (
              try listening @ listen ~icy (port + 1)
              with exn ->
                close_listening listening;
                raise exn)
            else listening
          in
          let listening = Atomic.make listening in
          let wake =
            accept_clients ~transport ~handler ~base_port:port listening
          in
          Concurrent_hashtbl.replace opened_ports port
            { handler; transport; listening; signal = wake };
          handler

  (* Asks the accept task to close the port; it decides under
     [registration_lock], so a registration made meanwhile keeps it open. *)
  let request_close_if_empty { handler; signal = wake; _ } =
    if is_empty handler then signal wake

  (* Add sources... This is tied up to sources lifecycle so
     no need to prevent early start *)
  let add_source ~pos ~transport ~port ~mountpoint ~icy source =
    Mutex.protect registration_lock (fun () ->
        let handler = get_handler ~pos ~transport ~icy port in
        let smount = Lang.descr_of_regexp mountpoint in
        let current = Atomic.get handler.sources in
        if List.exists (fun (r, _) -> Lang.descr_of_regexp r = smount) current
        then
          Lang.raise_error ~pos ~message:"Mountpoint is already taken!" "http"
        else ();
        log#important "Adding mountpoint '%s' on port %i" smount port;
        Atomic.set handler.sources ((mountpoint, source) :: current))

  (* Remove source. *)
  let remove_source ~port ~mountpoint () =
    Mutex.protect registration_lock (fun () ->
        let ({ handler; _ } as p) = Concurrent_hashtbl.find opened_ports port in
        let smount = Lang.descr_of_regexp mountpoint in
        let current = Atomic.get handler.sources in
        assert (
          List.exists (fun (r, _) -> Lang.descr_of_regexp r = smount) current);
        log#important "Removing mountpoint '%s' on port %i" smount port;
        Atomic.set handler.sources
          (List.filter (fun (r, _) -> Lang.descr_of_regexp r <> smount) current);
        request_close_if_empty p)

  let add_http_handler ?(override = false) ~pos ~transport ~port ~verb ~path h =
    let registration =
      { port; verb; path; http_handler = h; removed = Atomic.make false }
    in
    Server.on_start (fun () ->
        Mutex.protect registration_lock (fun () ->
            if not (Atomic.get registration.removed) then (
              let handler = get_handler ~pos ~transport ~icy:false port in
              let spath = string_of_route_path path in
              let same r = r.verb = verb && same_route_path r.path path in
              if (not override) && List.exists same (Atomic.get handler.http)
              then
                Lang.raise_error ~pos
                  ~message:
                    (Printf.sprintf
                       "Handler for '%s %s' is already registered on port %i"
                       (string_of_verb verb) spath port)
                  "http";
              let rec insert = function
                | r :: rest when same r ->
                    log#severe
                      "Handler for '%s %s' on port %i shadows an earlier one."
                      (string_of_verb verb) spath port;
                    registration :: r :: rest
                | r :: rest -> r :: insert rest
                | [] -> [registration]
              in
              log#important "Adding handler for '%s %s' on port %i"
                (string_of_verb verb) spath port;
              Atomic.set handler.http (insert (Atomic.get handler.http)))));
    registration

  let unregister ~port matches =
    match Concurrent_hashtbl.find_opt opened_ports port with
      | None -> ()
      | Some ({ handler; _ } as p) ->
          let removed, remaining =
            List.partition matches (Atomic.get handler.http)
          in
          List.iter
            (fun r ->
              Atomic.set r.removed true;
              log#important "Removing handler for '%s %s' on port %i"
                (string_of_verb r.verb)
                (string_of_route_path r.path)
                port)
            removed;
          Atomic.set handler.http remaining;
          request_close_if_empty p

  let remove_http_handler registration =
    Mutex.protect registration_lock (fun () ->
        Atomic.set registration.removed true;
        unregister ~port:registration.port (fun r -> r == registration))
end

module Harbor = Make (Http_transport)
include Harbor
