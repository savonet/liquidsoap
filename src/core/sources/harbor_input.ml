(*****************************************************************************

  Liquidsoap, a programmable stream generator.
  Copyright 2003-2026 Savonet team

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

module Http = Liq_http

let address_resolver s =
  let s = Harbor.file_descr_of_socket s in
  Utils.name_of_sockaddr ~rev_dns:Harbor.conf_revdns#get (Unix.getpeername s)

let should_shutdown = Atomic.make false

let () =
  Lifecycle.before_core_shutdown ~name:"input.harbor shutdown" (fun () ->
      Atomic.set should_shutdown true)

let extract_mime stype =
  try
    let sub = Re.Pcre.exec ~rex:(Re.Pcre.regexp "^([^;]+);.*$") stype in
    Re.Pcre.get_substring sub 1
  with Not_found -> stype

(* Create a regexp that exactly matches the given string *)
let regexp_of_string s =
  let escaped = Re.Pcre.quote s in
  let descr = "^" ^ escaped ^ "$" in
  { Lang_regexp.descr; flags = []; regexp = Re.Pcre.regexp descr }

(** A source client's socket, shared by harbor while it writes the reply and by
    the tasks reading it. It is closed only once it is aborted and unused, so a
    descriptor is never freed under a task that may still watch or read it. Each
    connection reserves the blocking slot its task may park in while waiting for
    the rest of a frame. *)
module Connection = struct
  type t = {
    socket : Harbor.socket;
    (* [-1] once closed. *)
    users : int Atomic.t;
    aborted : bool Atomic.t;
    release_slot : unit -> unit;
  }

  (** Created in use by harbor, which hands its use back after the reply. *)
  let create socket =
    {
      socket;
      users = Atomic.make 1;
      aborted = Atomic.make false;
      release_slot = Scheduler.reserve_blocking ();
    }

  let close_unused c =
    Atomic.compare_and_set c.users 0 (-1)
    && begin
      (try Harbor.close c.socket with _ -> ());
      c.release_slot ();
      true
    end

  let rec acquire c =
    match Atomic.get c.users with
      | n when n < 0 || Atomic.get c.aborted -> false
      | n -> Atomic.compare_and_set c.users n (n + 1) || acquire c

  let release c =
    if Atomic.fetch_and_add c.users (-1) = 1 && Atomic.get c.aborted then
      ignore (close_unused c)

  (* The socket is only shut down while holding a use, so that it cannot be
     closed and its descriptor reused in between. *)
  let abort c =
    Atomic.set c.aborted true;
    let rec shut_down () =
      match Atomic.get c.users with
        | n when n < 0 -> ()
        | 0 -> if not (close_unused c) then shut_down ()
        | n ->
            if Atomic.compare_and_set c.users n (n + 1) then (
              (try
                 Unix.shutdown
                   (Harbor.file_descr_of_socket c.socket)
                   Unix.SHUTDOWN_ALL
               with _ -> ());
              release c)
            else shut_down ()
    in
    shut_down ()

  (** Gives up a connection harbor still owns, without touching its socket. *)
  let forget c =
    Atomic.set c.users (-1);
    c.release_slot ()

  let has_data c =
    c.socket#pending
    ||
    let fd = Harbor.file_descr_of_socket c.socket in
    match Utils.select [fd] [] [] 0. with [], _, _ -> false | _ -> true
end

class virtual http_input_base ~dumpfile ~logfile ~bufferize ~max ~replay_meta
  ~login ~debug ~timeout () =
  object (self)
    inherit Source.active_source ~name:"input.harbor" ()
    inherit! Generated.source ~empty_on_abort:false ~replay_meta ~bufferize ()
    val relay : Connection.t option Atomic.t = Atomic.make None
    val mutable pending_headers : (string * string) list = []
    val mutable pending_metadata : Frame.Metadata.t option = None

    (** Function to read on socket. *)
    val mutable relay_read = fun _ _ _ -> assert false

    val mutable create_decoder = fun _ -> assert false
    val mime_type : string option Atomic.t = Atomic.make None
    val mutable dump = None
    val mutable logf = None
    val bytes_read = Atomic.make 0
    method bytes_read = Atomic.get bytes_read
    method private count_read n = ignore (Atomic.fetch_and_add bytes_read n)

    val on_connect : ((string * string) list -> unit) Callbacks.t =
      Callbacks.create ()

    initializer
      self#on_wake_up (fun () ->
          Generator.set_max_length self#buffer
            (Some (Frame.main_of_seconds max)));
      self#on_sleep (fun () -> self#disconnect)

    method register_on_connect fn = Callbacks.register on_connect fn
    method on_connect fn = Callbacks.add on_connect fn
    val on_disconnect = Callbacks.create ()
    method register_on_disconnect fn = Callbacks.register on_disconnect fn
    method on_disconnect fn = Callbacks.add on_disconnect fn
    val mutable on_relay : (unit -> unit) option = None
    method on_relay fn = on_relay <- Some fn

    method connected_client =
      Option.map
        (fun c -> address_resolver c.Connection.socket)
        (Atomic.get relay)

    method private relaying c =
      match Atomic.get relay with Some c' -> c' == c | None -> false

    method status_cmd =
      match self#connected_client with
        | Some addr -> Printf.sprintf "source client connected from %s" addr
        | None -> "no source client connected"

    method private output = if self#is_ready then ignore self#get_frame
    method reset = self#disconnect
    method buffer_length_cmd = Frame.seconds_of_audio self#length
    method login : string * (Harbor.login_args -> bool) = login
    method fallible = true

    (* Insert metadata *)
    method encode_metadata m =
      (* Metadata may contain only the "song" value
       * or "artist" and "title". Here, we use "song"
       * as the "title" field if "title" is not provided. *)
      let m =
        if not (Frame.Metadata.mem "title" m) then (
          try Frame.Metadata.add "title" (Frame.Metadata.find "song" m) m
          with _ -> m)
        else m
      in
      self#log#important "New metadata chunk %s -- %s."
        (try Frame.Metadata.find "artist" m with _ -> "?")
        (try Frame.Metadata.find "title" m with _ -> "?");
      if self#is_up then Generator.add_metadata self#buffer m
      else pending_metadata <- Some m

    method get_mime_type = Atomic.get mime_type

    method private read_from c =
      let t0 = Unix.gettimeofday () in
      let socket = c.Connection.socket in
      fun buf ofs len ->
        let input =
          if not (self#relaying c) then 0
          else (
            try
              let rec f () =
                try
                  socket#wait_for ~log:(self#log#info "%s") `Read timeout;
                  relay_read socket buf ofs len
                with Harbor.Retry -> f ()
              in
              f ()
            with
              | Tutils.Exit -> 0
              | Harbor.Websocket_closed ->
                  self#log#info "Client closed the connection.";
                  (try self#disconnect_connection c with _ -> ());
                  0
              | e ->
                  let bt = Printexc.get_backtrace () in
                  Utils.log_exception ~log:self#log ~bt
                    (Printf.sprintf "Error while reading from client: %s"
                       (Printexc.to_string e));
                  (try self#disconnect_connection c with _ -> ());
                  0)
        in
        self#count_read input;
        begin match dump with
          | Some b ->
              output_string b (Bytes.sub_string buf 0 input);
              flush b
          | None -> ()
        end;
        begin match logf with
          | Some b ->
              let time = (Unix.gettimeofday () -. t0) /. 60. in
              Printf.fprintf b "%f %d\n%!" time self#length
          | None -> ()
        end;
        input

    (* Decodes while the socket has data, then parks on it without holding a
       thread. A frame arriving in pieces is waited for in the reserved slot. *)
    method private feed c =
      self#log#important "Decoding...";
      let read = self#read_from c in
      let input = { Decoder.read; tell = None; length = None; lseek = None } in
      let decoder = ref None in
      let stop () =
        Option.iter (fun (d, _) -> d.Decoder.close ()) !decoder;
        Connection.release c;
        []
      in
      let check () =
        if not (self#relaying c) then failwith "relaying stopped";
        if Atomic.get should_shutdown then failwith "shutdown called"
      in
      let decode () =
        let d, buffer =
          match !decoder with
            | Some d -> d
            | None ->
                let d = create_decoder input in
                decoder := Some d;
                d
        in
        d.Decoder.decode buffer
      in
      let rec handler events =
        try
          check ();
          if
            events <> []
            && not
                 (List.exists (function `Read _ -> true | _ -> false) events)
          then raise (Tutils.Timeout timeout);
          decode ();
          while Connection.has_data c do
            check ();
            decode ()
          done;
          [task ()]
        with exn ->
          let bt = Printexc.get_raw_backtrace () in
          Generator.add_track_mark self#buffer;
          Utils.log_exception ~log:self#log
            ~bt:(Printexc.raw_backtrace_to_string bt)
            (Printf.sprintf "Feeding stopped: %s" (Printexc.to_string exn));
          self#disconnect_connection c;
          let tasks = stop () in
          if debug then Printexc.raise_with_backtrace exn bt;
          tasks
      and task () =
        {
          Scheduler.Task.priority = `Threaded;
          events =
            [`Read (Harbor.file_descr_of_socket c.socket); `Delay timeout];
          handler;
        }
      in
      Scheduler.Task.add
        { (task ()) with events = [`Delay 0.]; handler = (fun _ -> handler []) }

    method virtual private register_decoder : string -> unit

    method private start_feed =
      self#register_decoder (Option.get (Atomic.get mime_type));
      Option.iter (Generator.add_metadata self#buffer) pending_metadata;
      pending_metadata <- None;
      self#run_callbacks ~prepare:Fun.id on_connect (fun fn () ->
          fn pending_headers);
      begin match dumpfile with
        | Some f -> (
            try dump <- Some (open_out_bin (Lang_string.home_unrelate f))
            with e ->
              self#log#severe "Could not open dump file: %s"
                (Printexc.to_string e))
        | None -> ()
      end;
      begin match logfile with
        | Some f -> (
            try logf <- Some (open_out_bin (Lang_string.home_unrelate f))
            with e ->
              self#log#severe "Could not open log file: %s"
                (Printexc.to_string e))
        | None -> ()
      end;
      match Atomic.get relay with
        | Some c when Connection.acquire c -> self#feed c
        | _ -> ()

    val mutable uri = ""
    method uri = uri
    val mutable groups = []
    method groups = groups

    method relay
        {
          Harbor.stype;
          uri = relay_uri;
          groups = relay_groups;
          headers;
          read;
          socket;
        } =
      uri <- relay_uri;
      groups <- relay_groups;
      let read = Option.value ~default:Harbor.read read in
      let c = Connection.create socket in
      let claimed = Some c in
      if not (Atomic.compare_and_set relay None claimed) then (
        Connection.forget c;
        raise Harbor.Mount_taken);
      let mime = extract_mime stype in
      Atomic.set mime_type (Some mime);
      pending_headers <- headers;
      relay_read <- read;
      (* A failure here, such as an unknown codec, is answered by harbor on a
         socket it keeps. *)
      (try Option.iter (fun fn -> fn ()) on_relay
       with exn ->
         let bt = Printexc.get_raw_backtrace () in
         ignore (Atomic.compare_and_set relay claimed None);
         Connection.forget c;
         Printexc.raise_with_backtrace exn bt);
      fun () -> Connection.release c

    method private close_connection c =
      Connection.abort c;
      (match dump with
        | Some f ->
            close_out f;
            dump <- None
        | None -> ());
      (match logf with
        | Some f ->
            close_out f;
            logf <- None
        | None -> ());
      self#run_callbacks ~prepare:Fun.id on_disconnect (fun fn () -> fn ())

    method disconnect =
      Option.iter self#close_connection (Atomic.exchange relay None)

    (* A task outliving its connection must not drop the client that replaced
       it. *)
    method private disconnect_connection c =
      match Atomic.get relay with
        | Some c' as current when c' == c ->
            if Atomic.compare_and_set relay current None then
              self#close_connection c
        | _ -> ()
  end

class http_input_server ~pos ~transport ~dumpfile ~logfile ~bufferize ~max ~icy
  ~port ~meta_charset ~icy_charset ~replay_meta ~mountpoint ~login ~debug
  ~timeout () =
  let mountpoint = regexp_of_string mountpoint in
  object (self)
    inherit
      http_input_base
        ~dumpfile ~logfile ~bufferize ~max ~replay_meta ~login ~debug ~timeout
          ()

    val mutable is_registered = false

    initializer
      self#on_wake_up (fun () ->
          Harbor.add_source ~pos ~transport ~port ~mountpoint ~icy
            {
              Harbor.relay = self#relay;
              login = self#login;
              icy_charset;
              meta_charset;
              encode_metadata = (fun ~mount:_ -> self#encode_metadata);
              get_mime_type = (fun ~mount:_ -> self#get_mime_type);
            };
          is_registered <- true);

      self#on_relay (fun () -> self#start_feed);

      self#on_sleep (fun () ->
          if is_registered then Harbor.remove_source ~port ~mountpoint ();
          is_registered <- false)

    method private register_decoder mime =
      match Decoder.get_stream_decoder ~ctype:self#content_type mime with
        | Some decoder ->
            let decoder args =
              let buffer =
                Decoder.mk_buffer ~ctype:self#content_type self#buffer
              in
              (decoder args, buffer)
            in
            create_decoder <- decoder
        | None -> raise Harbor.Unknown_codec
  end

let login_t =
  Lang.record_t
    [
      ("address", Lang.string_t);
      ("method", Lang.string_t);
      ("uri", Lang.string_t);
      ("query", Lang.metadata_t);
      ("user", Lang.string_t);
      ("password", Lang.string_t);
      ("headers", Lang.metadata_t);
    ]

let proto ?(buffer_default = 12.) mountpoint_t =
  [
    ( "buffer",
      Lang.float_t,
      Some (Lang.float buffer_default),
      Some
        "Duration of the pre-buffered data (in seconds). Default value is set \
         to make it possible to use `crossfade` transitions with \
         `input.harbor`. You might be able to reduce it but, in this case, \
         make sure to not use the operator with `crossfade` or make sure that \
         it has enough buffered data for it." );
    ( "max",
      Lang.float_t,
      Some (Lang.float 20.),
      Some "Maximum duration of the buffered data (in seconds)." );
    ( "timeout",
      Lang.getter_t Lang.float_t,
      Some (Lang.float 30.),
      Some
        "Timeout for source connections, in seconds. `input.harbor` reads it \
         when it is created, `input.harbor.dynamic` when each client connects."
    );
    ("user", Lang.string_t, Some (Lang.string "source"), Some "Source user.");
    ( "password",
      Lang.string_t,
      Some (Lang.string "hackme"),
      Some "Source password." );
    ( "port",
      Lang.int_t,
      Some (Lang.int 8005),
      Some "Port used to connect to the source." );
    ( "transport",
      Lang.http_transport_base_t,
      Some (Lang.base_http_transport Http.unix_transport),
      Some
        "Http transport. Use `http.transport.ssl`, when available, to enable \
         HTTPS output" );
    ( "icy",
      Lang.bool_t,
      Some (Lang.bool false),
      Some "Enable ICY (shoutcast) protocol." );
    ( "icy_metadata_charset",
      Lang.nullable_t Lang.string_t,
      Some Lang.null,
      Some
        "ICY (shoutcast) metadata charset. Guessed if null. Default for \
         shoutcast is ISO-8859-1. Set to that value if all your clients send \
         metadata using this charset and automatic detection is not working \
         for you." );
    ( "metadata_charset",
      Lang.nullable_t Lang.string_t,
      Some Lang.null,
      Some
        "Metadata charset for non-ICY (shoutcast) source protocols. Guessed if \
         null." );
    ( "replay_metadata",
      Lang.bool_t,
      Some (Lang.bool false),
      Some
        "Replay last known metadata when switching back to this source. This \
         helps when source has dropped due to temporary connection issues." );
    ( "auth",
      Lang.nullable_t (Lang.fun_t [(false, "", login_t)] Lang.bool_t),
      Some Lang.null,
      Some
        "Authentication function. Receives a record with: `user`, `password`, \
         `uri` (request URI), `query` (URL query parameters as a list of \
         key-value pairs), `address` (client network address) and `method` \
         (connection method: `\"PUT\"` or `\"POST\"` for HTTP source \
         connections, `\"SOURCE\"` for Xaudiocast/ICE sources, `\"ICY\"` for \
         Shoutcast/ICY sources, `\"WEBSOCKET\"` for WebSocket sources, \
         `\"GET\"` for ICY metadata updates), and `headers` (the request \
         headers, lowercase names, empty for ICY sources) and returns `true` \
         if the user should be granted access for this login. A request \
         without credentials is refused unless `accept` is given, in which \
         case it is passed empty ones. Override any other method if used." );
    ( "accept",
      Lang.nullable_t
        (Lang.fun_t
           [(false, "", login_t)]
           (Lang.nullable_t
              (Lang.optional_record_t
                 [("refuse", Lang.nullable_t Harbor_refusal.t)]))),
      Some Lang.null,
      Some
        "Admission of a source client that passed `auth`, with the same \
         record. It also runs for the `GET` logins of ICY metadata updates. A \
         decision with `refuse = {status, reason, headers?}` refuses the \
         client with that reply and an empty body; `null` or no `refuse` \
         admits it. A refusal whose status is outside 300 to 599, or with a \
         line break in its reason or headers, and a function that raises, \
         refuse with `403 Forbidden`." );
    ( "dumpfile",
      Lang.nullable_t Lang.string_t,
      Some Lang.null,
      Some "Dump stream to file, for debugging purpose. Disabled if null." );
    ( "logfile",
      Lang.nullable_t Lang.string_t,
      Some Lang.null,
      Some "Log buffer status to file, for debugging purpose. Disabled if null."
    );
    ( "debug",
      Lang.bool_t,
      Some (Lang.bool false),
      Some "Run in debugging mode by not catching some exceptions." );
    ("", mountpoint_t, None, Some "Mountpoint to look for.");
  ]

type 'a parse_result = {
  pos : Pos.t list;
  mountpoint : 'a;
  login : string * (Harbor.login_args -> bool);
  debug : bool;
  timeout : unit -> float;
  icy : bool;
  icy_charset : string option;
  meta_charset : string option;
  replay_meta : bool;
  port : int;
  transport : Http.transport;
  dumpfile : string option;
  logfile : string option;
  bufferize : float;
  max : float;
}

let parse_mountpoint_string v =
  let mountpoint = Lang.to_string v in
  if mountpoint <> "" && mountpoint.[0] = '/' then mountpoint
  else Printf.sprintf "/%s" mountpoint

let log = Log.make ["input"; "harbor"]

let refuse_forbidden () =
  raise
    (Harbor.Refused
       { Harbor_refusal.status = 403; reason = "Forbidden"; headers = [] })

(* [accept]'s decision: raises [Harbor.Refused] when it refuses. *)
let apply_accept accept record =
  match
    try
      Lang.to_option (Lang.apply accept [("", record)])
      |> Option.map (fun decision ->
          let fields, _ = Lang.split_meths decision in
          Option.bind (List.assoc_opt "refuse" fields) Lang.to_option
          |> Option.map Harbor_refusal.of_value)
    with exn ->
      let bt = Printexc.get_backtrace () in
      Utils.log_exception ~log ~bt
        (Printf.sprintf "Source admission failed: %s" (Printexc.to_string exn));
      refuse_forbidden ()
  with
    | Some (Some refusal) -> raise (Harbor.Refused refusal)
    | _ -> ()

let parse_args ~parse_mountpoint p =
  let mountpoint = parse_mountpoint (List.assoc "" p) in
  let default_user = Lang.to_string (List.assoc "user" p) in
  let default_password = Lang.to_string (List.assoc "password" p) in
  let debug = Lang.to_bool (List.assoc "debug" p) in
  let timeout = Lang.to_float_getter (List.assoc "timeout" p) in
  let icy = Lang.to_bool (List.assoc "icy" p) in
  let icy_charset =
    Lang.to_valued_option Lang.to_string (List.assoc "icy_metadata_charset" p)
  in
  let meta_charset =
    Lang.to_valued_option Lang.to_string (List.assoc "metadata_charset" p)
  in
  let replay_meta = Lang.to_bool (List.assoc "replay_metadata" p) in
  let port = Lang.to_int (List.assoc "port" p) in
  let transport = Lang.to_http_transport (List.assoc "transport" p) in
  let auth_function = Lang.to_option (List.assoc "auth" p) in
  let accept = Lang.to_option (List.assoc "accept" p) in
  let login
      { Harbor.socket; meth; uri; query; user; password; credentials; headers }
      =
    let user, password =
      let f = Charset.convert in
      (f user, f password)
    in
    let default_login = user = default_user && password = default_password in
    let pairs l =
      Lang.list
        (List.map
           (fun (k, v) -> Lang.product (Lang.string k) (Lang.string v))
           l)
    in
    let record =
      Lang.record
        [
          ("address", Lang.string (address_resolver socket));
          ("method", Lang.string meth);
          ("uri", Lang.string uri);
          ("query", pairs query);
          ("user", Lang.string user);
          ("password", Lang.string password);
          ("headers", pairs headers);
        ]
    in
    let logged_in =
      match auth_function with
        | _ when (not credentials) && Option.is_none accept -> false
        | Some auth_function ->
            Lang.to_bool (Lang.apply auth_function [("", record)])
        | None -> default_login
    in
    if logged_in then
      Option.iter (fun accept -> apply_accept accept record) accept;
    logged_in
  in
  let login = (default_user, login) in
  let dumpfile =
    Lang.to_valued_option Lang.to_string (List.assoc "dumpfile" p)
  in
  let logfile = Lang.to_valued_option Lang.to_string (List.assoc "logfile" p) in
  let bufferize = Lang.to_float (List.assoc "buffer" p) in
  let max = Lang.to_float (List.assoc "max" p) in
  if bufferize >= max then
    raise
      (Error.Invalid_value
         ( List.assoc "max" p,
           "Maximum buffering inferior to pre-buffered data",
           [] ));
  let pos = Lang.pos p in
  {
    pos;
    mountpoint;
    login;
    debug;
    timeout;
    icy;
    icy_charset;
    meta_charset;
    replay_meta;
    port;
    transport;
    dumpfile;
    logfile;
    bufferize;
    max;
  }

let meth () =
  [
    Lang.
      {
        name = "stop";
        scheme = ([], Lang.fun_t [] Lang.unit_t);
        descr =
          "Disconnect the client currently connected to the harbor. Does \
           nothing if no client is connected.";
        value =
          (fun s ->
            Lang.val_fun [] (fun _ ->
                s#disconnect;
                Lang.unit));
      };
    {
      name = "connected_client";
      scheme = ([], Lang.fun_t [] (Lang.nullable_t Lang.string_t));
      descr =
        "Returns the address of the client currently connected, if there is \
         one.";
      value =
        (fun s ->
          Lang.val_fun [] (fun _ ->
              match s#connected_client with
                | Some c -> Lang.string c
                | None -> Lang.null));
    };
    {
      name = "bytes_read";
      scheme = ([], Lang.fun_t [] Lang.int_t);
      descr = "Bytes read from source clients since the input was created.";
      value = (fun s -> Lang.val_fun [] (fun _ -> Lang.int s#bytes_read));
    };
    {
      name = "status";
      scheme = ([], Lang.fun_t [] Lang.string_t);
      descr = "Current status of the input.";
      value = (fun s -> Lang.val_fun [] (fun _ -> Lang.string s#status_cmd));
    };
    {
      name = "buffer_length";
      scheme = ([], Lang.fun_t [] Lang.float_t);
      descr = "Length of the buffer (in seconds).";
      value =
        (fun s -> Lang.val_fun [] (fun _ -> Lang.float s#buffer_length_cmd));
    };
  ]

let callbacks () =
  [
    {
      Lang_source.name = "on_connect";
      params = [];
      descr =
        "when a source is connected. Its receives the list of headers, of the \
         form: (<label>,<value>). All labels are lowercase.";
      register_deprecated_argument = true;
      arg_t = [(false, "", Lang.metadata_t)];
      register =
        (fun ~params:_ s on_connect ->
          let on_connect m = on_connect [("", Lang.metadata_list m)] in
          s#register_on_connect on_connect);
    };
    {
      name = "on_disconnect";
      params = [];
      descr = "when a source is disconnected.";
      register_deprecated_argument = true;
      arg_t = [];
      register =
        (fun ~params:_ s f -> s#register_on_disconnect (fun () -> f []));
    };
  ]

let input_harbor =
  Lang.add_operator ~base:Modules.input "harbor" ~return_t:(Lang.univ_t ())
    ~callbacks:(callbacks ()) ~meth:(meth ()) ~category:(`Input `Active)
    ~descr:
      "Create a source that receives a http/icecast stream and forwards it as \
       a stream." (proto Lang.string_t) (fun p ->
      let {
        pos;
        mountpoint;
        login;
        debug;
        timeout;
        icy;
        icy_charset;
        meta_charset;
        replay_meta;
        port;
        transport;
        dumpfile;
        logfile;
        bufferize;
        max;
      } =
        parse_args ~parse_mountpoint:parse_mountpoint_string p
      in
      new http_input_server
        ~pos ~transport ~timeout:(timeout ()) ~bufferize ~max ~login ~mountpoint
        ~dumpfile ~logfile ~icy ~port ~icy_charset ~meta_charset ~replay_meta
        ~debug ())
