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

exception Bind_error of string

let () =
  Printexc.register_printer (function
    | Bind_error msg ->
        Some
          (Printf.sprintf "Error while trying to bind server/telnet socket: %s"
             msg)
    | _ -> None)

let conf =
  Dtools.Conf.void
    ~p:(Configure.conf#plug "server")
    "Server configuration"
    ~comments:
      [
        "The server is an abstract text-command-based communication protocol, ";
        "which can be used through several interfaces.";
      ]

let conf_timeout =
  Dtools.Conf.float ~p:(conf#plug "timeout") ~d:30.
    "Timeout for read/write operations."
    ~comments:["A negative value disables timeout."]

let get_timeout () =
  let t = conf_timeout#get in
  if t < 0. then infinity else t

let conf_socket =
  Dtools.Conf.bool ~p:(conf#plug "socket") ~d:false
    "Support for communication via a UNIX domain socket interface"
    ~comments:
      [
        "The main advantage of this method is that you can set very precisely";
        "the access permissions for the socket, just like for any other file.";
        "A useful command to use this interface is: \"socat stdin \
         unix:<path>\".";
      ]

let conf_socket_path =
  Dtools.Conf.string ~p:(conf_socket#plug "path") ~d:"<sysrundir>/<script>.sock"
    "Path of the UNIX domain socket"
    ~comments:
      [
        "In this filename, `<pid>`, `<script>` and `<sysrundir>` are replaced ";
        "by their respective values: PID of the instance of liquidsoap,";
        "base name of the .liq script (if any), default runtime data directory.";
      ]

let conf_socket_perms =
  Dtools.Conf.int
    ~p:(conf_socket#plug "permissions")
    ~d:0o600 "Socket permissions, up to umask. Not applied on Windows."
    ~comments:
      [
        "This parameter is better written in octal notation. Although you can ";
        "write octal numbers like 0o660, they are not displayed back in octal. ";
        "For example, the default value 384 is the decimal for 0o600.";
      ]

let conf_telnet =
  Dtools.Conf.bool ~p:(conf#plug "telnet") ~d:false
    "Support for communication via a telnet interface"
    ~comments:
      [
        "This allows you to communicate with the server via a telnet interface,";
        "i.e., a simple text-based communication over TCP.";
        "The standard \"telnet\" command will allow you to communicate through";
        "that interface, as well as the telnet libraries available in most";
        "script languages.";
        "Since there is currently no authentication, you should be careful";
        "about who can access this interface: either restrict it to connections";
        "from localhost (using the bind_addr param) or set up a firewall.";
      ]

let conf_telnet_bind_addr =
  Dtools.Conf.string
    ~p:(conf_telnet#plug "bind_addr")
    ~d:"127.0.0.1"
    "Network mask from which the telnet server should accept connections"

let conf_telnet_port =
  Dtools.Conf.int ~p:(conf_telnet#plug "port") ~d:1234
    "Port on which the telnet server should listen"

let conf_telnet_revdns =
  Dtools.Conf.bool
    ~p:(conf_telnet#plug "revdns")
    ~d:false
    "Perform reverse DNS lookup to get the client's hostname from its IP."

let log = Log.make ["server"]
let conf_log = Dtools.Conf.void ~p:(conf#plug "log") "Log configuration."

let conf_log_level =
  Dtools.Conf.int ~p:(conf_log#plug "level") ~d:3
    "Default log level for messages."

(* {1 Manage available commands} *)

type namespace = string list

(* This needs to be thread safe: (un)registering is done in wakeup/sleep which
   can be called from arbitrary clock threads. *)
let lock = Mutex.create ()

let commands : (string, (string -> string) * string * string) Hashtbl.t =
  Hashtbl.create 50

let to_string = String.concat "."
let prefix_ns cmd ns = to_string (ns @ [cmd])

(* Add your commands. *)
let add ~ns ?usage ~descr cmd handler =
  let usage = match usage with None -> cmd | Some u -> u in
  let usage = prefix_ns usage ns in
  Mutex.protect lock (fun () ->
      let name = prefix_ns cmd ns in
      if Hashtbl.mem commands name then
        log#f (conf_log_level#get - 1)
          "Server command %s already registered! Previous definition replaced."
          name
      else ();
      Hashtbl.replace commands (prefix_ns cmd ns) (handler, usage, descr))

(* ... and maybe remove them. *)
let remove ~ns cmd =
  Mutex.protect lock (fun () -> Hashtbl.remove commands (prefix_ns cmd ns))

type command = {
  name : string;
  usage : string;
  descr : string;
  handler : string -> string;
}

let registered_commands () =
  Mutex.protect lock (fun () ->
      Hashtbl.fold
        (fun name (handler, usage, descr) l ->
          { name; usage; descr; handler } :: l)
        commands [])

(* Providers of commands computed each time commands are looked up or listed.
   They are called without holding [lock], so that they can list the
   registered commands. *)
let dynamic : (unit -> command list) list Atomic.t = Atomic.make []

let add_dynamic f =
  let rec add () =
    let l = Atomic.get dynamic in
    if not (Atomic.compare_and_set dynamic l (l @ [f])) then add ()
  in
  add ()

(* Threads currently running providers. A provider that runs a command, e.g.
   through [exec], would otherwise look up dynamic commands again and recurse
   forever: nested lookups get no dynamic commands. *)
let providing = Hashtbl.create 10
let providing_lock = Mutex.create ()

let call_providers () =
  let id = Thread.id (Thread.self ()) in
  if Mutex.protect providing_lock (fun () -> Hashtbl.mem providing id) then []
  else (
    Mutex.protect providing_lock (fun () -> Hashtbl.replace providing id ());
    Fun.protect
      ~finally:(fun () ->
        Mutex.protect providing_lock (fun () -> Hashtbl.remove providing id))
      (fun () ->
        List.concat_map
          (fun f ->
            try f ()
            with exn ->
              log#important "Dynamic server commands failed: %s"
                (Printexc.to_string exn);
              [])
          (Atomic.get dynamic)))

(* Registered commands take precedence over dynamic ones. *)
let dynamic_commands () =
  call_providers ()
  |> List.filter (fun { name; _ } ->
      not (Mutex.protect lock (fun () -> Hashtbl.mem commands name)))

let find name =
  match Mutex.protect lock (fun () -> Hashtbl.find_opt commands name) with
    | Some (handler, usage, descr) -> { name; usage; descr; handler }
    | None -> List.find (fun c -> c.name = name) (dynamic_commands ())

type ('a, 'b) interruption = { payload : 'a; after : 'b -> string }
type write = (string, unit) interruption

exception Write of write

let write ~after payload = raise (Write { payload; after })

type read = (Duppy.Io.marker, string) interruption

exception Read of read

let read ~after payload = raise (Read { payload; after })

(* The usage string sums up all the commands... *)
let usage () =
  (* Keep the command that [find] would pick for each name. *)
  let seen = Hashtbl.create 50 in
  let l =
    List.filter_map
      (fun { name; usage; _ } ->
        if Hashtbl.mem seen name then None
        else (
          Hashtbl.add seen name ();
          Some (name, usage)))
      (registered_commands () @ dynamic_commands ())
  in
  let compare (x, _) (y, _) = -compare x y in
  let l = List.sort compare l in
  List.fold_left
    (fun s (_, u) ->
      let sep = if s = "" then "└─" else "├─" in
      Printf.sprintf "\r\n%s %s" sep u ^ s)
    "" l

(** {1 Handling of a client} *)

(** The very-builtin commands *)
let () =
  let add = add ~ns:[] in
  add "exit" ~descr:"Close current server session." (fun _ -> raise Exit);
  add "quit" ~descr:"Close current server session." (fun _ -> raise Exit);
  add "help" ~usage:"help [<command>]"
    ~descr:"Get information on available commands." (fun args ->
      try
        let args = String.trim args in
        if args = "" then raise Not_found;
        let { usage = us; descr = d; _ } = find args in
        Printf.printf "Done\n%!";
        Printf.sprintf "Usage: %s\r\n  %s" us d
      with Not_found ->
        (if args <> "" then "No such command: " ^ args ^ "\r\n" else "")
        ^ "Available commands:" ^ usage () ^ "\r\n\r\n"
        ^ "Type \"help <command>\" for more information.")

(** Execute a command. *)
let exec s =
  let s, args =
    try
      let c = String.index s ' ' in
      (String.sub s 0 c, String.sub s (c + 1) (String.length s - c - 1))
    with Not_found -> (s, "")
  in
  try (find s).handler args with
    | Write opts -> raise (Write opts)
    | Read opts -> raise (Read opts)
    | Exit -> raise Exit
    | Not_found ->
        "ERROR: unknown command, type \"help\" to get a list of commands."
    | e -> Printf.sprintf "ERROR: %s" (Printexc.to_string e)

let handle_client ~tcp socket ip =
  let log_failure = function
    | Duppy.Io.Io_error | Duppy.Io.Too_large -> ()
    | Duppy.Io.Timeout ->
        log#f (conf_log_level#get + 1)
          "Timeout reached while communicating to client %s." ip
    | Duppy.Io.Unix (c, p, m, bt) ->
        log#f (conf_log_level#get + 1) "%s%s"
          (Printexc.to_string (Unix.Unix_error (c, p, m)))
          (if conf_log_level#get > 4 then
             "\n" ^ Printexc.raw_backtrace_to_string bt
           else "")
    | Duppy.Io.Unknown (e, bt) ->
        log#f (conf_log_level#get + 1) "%s%s" (Printexc.to_string e)
          (if conf_log_level#get > 4 then
             "\n" ^ Printexc.raw_backtrace_to_string bt
           else "")
  in
  let h = Duppy.Io.handle Scheduler.raw socket in
  let read marker =
    Duppy.Io.read ~timeout:(get_timeout ()) ~priority:`Non_blocking h marker
  in
  let write s =
    Duppy.Io.write ~timeout:(get_timeout ()) ~priority:`Non_blocking h
      (Bytes.of_string s)
  in
  let close () = try Unix.close socket with _ -> () in
  let rec answer exec =
    try exec () with
      | Write opts ->
          (* Make writes synchronous by turning TCP_NODELAY off and on. *)
          if tcp then Unix.setsockopt socket Unix.TCP_NODELAY false;
          write opts.payload;
          if tcp then Unix.setsockopt socket Unix.TCP_NODELAY true;
          answer opts.after
      | Read opts ->
          let ret = read opts.payload in
          answer (fun () -> opts.after ret)
  in
  let rec process () =
    let req = read (Duppy.Io.Split "[\r\n]+") in
    (* A command can block, and holds a non-blocking priority until here. *)
    Scheduler.reschedule ~priority:`Threaded ();
    let ans = answer (fun () -> exec req) in
    write ans;
    write "\r\nEND\r\n";
    process ()
  in
  let goodbye msg =
    try
      write msg;
      log#f conf_log_level#get "Client %s disconnected." ip
    with Duppy.Io.Error failure ->
      log_failure failure;
      log#f conf_log_level#get "Client %s disconnected while saying goodbye..!"
        ip
  in
  Scheduler.run (fun () ->
      (try process () with
        | Exit -> goodbye "Bye!\r\n"
        | Duppy.Io.Error Duppy.Io.Timeout ->
            goodbye "Connection timed out.. Bye!\r\n"
        | Duppy.Io.Error failure ->
            log_failure failure;
            log#f conf_log_level#get
              "Client %s disconnected without saying goodbye..!" ip
        | _ ->
            log#f conf_log_level#get
              "Client %s disconnected without saying goodbye..!" ip);
      close ())

(* {1 The server} *)
let start_socket () =
  let socket_path = Utils.subst_vars conf_socket_path#get in
  let socket_name = Filename.basename socket_path in
  let socket_dir = Filename.dirname socket_path in
  let bind_addr = Unix.ADDR_UNIX socket_path in
  let rights = conf_socket_perms#get in
  let max_conn = 10 in
  let sock = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let rec incoming _ =
    (try
       let socket, caller = Http.accept ~timeout:(get_timeout ()) sock in
       let ip = Utils.name_of_sockaddr ~rev_dns:conf_telnet_revdns#get caller in
       log#f conf_log_level#get "New client %s." ip;
       handle_client ~tcp:false socket ip
     with e ->
       log#f (conf_log_level#get - 1) "Failed to accept new client: %S"
         (Printexc.to_string e));
    [
      {
        Scheduler.Task.priority = `Non_blocking;
        events = [`Read sock];
        handler = incoming;
      };
    ]
  in
  if not (Utils.dir_exists socket_dir) then
    failwith (Printf.sprintf "Unknown directory for the socket: %s" socket_dir)
  else ();
  if Sys.file_exists socket_path then Unix.unlink socket_path else ();
  begin try Unix.bind sock bind_addr
  with exn -> raise (Bind_error (Printexc.to_string exn))
  end;
  log#f conf_log_level#get "Socket created at %s." socket_path;
  Unix.listen sock max_conn;
  Lifecycle.after_scheduler_shutdown ~name:"server socket cleanup" (fun () ->
      log#f conf_log_level#get "Unlink %s" socket_name;
      Unix.close sock;
      Unix.unlink socket_path);
  if not Sys.win32 then Unix.chmod socket_path rights;
  Scheduler.Task.add
    {
      Scheduler.Task.priority = `Non_blocking;
      events = [`Read sock];
      handler = incoming;
    }

let start_telnet () =
  let port = conf_telnet_port#get in
  let bind_addr_inet = Unix.inet_addr_of_string conf_telnet_bind_addr#get in
  let bind_addr = Unix.ADDR_INET (bind_addr_inet, port) in
  let max_conn = 10 in
  let sock = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  let () =
    (* The socket has to be closed for restart to work, and this has to be
       done after duppy has stopped using it. *)
    Lifecycle.after_scheduler_shutdown ~name:"telnet cleanup" (fun () ->
        log#f conf_log_level#get "Closing socket.";
        Unix.close sock)
  in
  (* Set TCP_NODELAY on the socket *)
  Unix.setsockopt sock Unix.TCP_NODELAY true;
  let rec incoming _ =
    (try
       let socket, caller = Unix_utils.accept ~cloexec:true sock in
       let ip = Utils.name_of_sockaddr ~rev_dns:conf_telnet_revdns#get caller in
       log#f conf_log_level#get "New client: %s." ip;
       handle_client ~tcp:true socket ip
     with e ->
       log#f (conf_log_level#get - 1) "Failed to accept new client: %S"
         (Printexc.to_string e));
    [
      {
        Scheduler.Task.priority = `Non_blocking;
        events = [`Read sock];
        handler = incoming;
      };
    ]
  in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  begin try Unix.bind sock bind_addr
  with exn -> raise (Bind_error (Printexc.to_string exn))
  end;
  Unix.listen sock max_conn;
  Scheduler.Task.add
    {
      Scheduler.Task.priority = `Non_blocking;
      events = [`Read sock];
      handler = incoming;
    }

let on_start_m = Mutex.create ()
let on_start_fns = ref []
let started = ref false

let on_start fn =
  if
    Mutex.protect on_start_m (fun () ->
        if !started then true
        else (
          on_start_fns := fn :: !on_start_fns;
          false))
  then fn ()

(* Callbacks are run outside of the lock: they may register further callbacks,
   which is why we keep draining until the queue is empty. [started] is only
   published once a round comes up empty so that a concurrent [on_start] either
   ends up in the next round or runs the callback itself. *)
let rec run_on_start_fns () =
  let fns =
    Mutex.protect on_start_m (fun () ->
        let fns = List.rev !on_start_fns in
        on_start_fns := [];
        if fns = [] then started := true;
        fns)
  in
  if fns <> [] then (
    List.iter (fun fn -> fn ()) fns;
    run_on_start_fns ())

let start () =
  if conf_telnet#get then start_telnet ();
  if conf_socket#get then start_socket ();
  run_on_start_fns ()

(* Re-wrap exec for external use *)
let exec s = try exec s with Exit -> "ERROR: Attempt to exit!"
