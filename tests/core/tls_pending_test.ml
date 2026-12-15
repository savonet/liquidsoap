(* A request larger than one read arrives as a single TLS record: once it is
   off the wire, the rest of it only lives in the TLS layer. *)
let request = "GET /" ^ String.make 3000 'a' ^ " HTTP/1.0\r\n\r\n"
let read_timeout = 2.

let fail fmt =
  Printf.ksprintf
    (fun s ->
      Printf.eprintf "FAIL: %s\n%!" s;
      exit 1)
    fmt

let listen () =
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt socket Unix.SO_REUSEADDR true;
  Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen socket 1;
  match Unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> (socket, port)
    | _ -> assert false

(* The client stays connected and silent until [f] returns, as a client
   waiting for a response does. *)
let with_connection (transport : Liq_http.transport) f =
  let listening, port = listen () in
  let served = Atomic.make false in
  let client =
    Thread.create
      (fun () ->
        let socket = transport#connect ~prefer:`Ipv4 "localhost" port in
        let data = Bytes.of_string request in
        assert (socket#write data 0 (Bytes.length data) = Bytes.length data);
        while not (Atomic.get served) do
          Thread.delay 0.05
        done;
        socket#close)
      ()
  in
  let fd, _ = Liq_http.accept ~timeout:5. listening in
  let wait event =
    let read, write = if event = `Read then ([fd], []) else ([], [fd]) in
    match Unix.select read write [] 5. with
      | [], [], _ -> fail "handshake: socket not ready after 5s"
      | _ -> ()
  in
  let socket = transport#server#handshake ~wait fd in
  Fun.protect
    ~finally:(fun () ->
      Atomic.set served true;
      Thread.join client;
      (try socket#close with _ -> ());
      Unix.close listening)
    (fun () -> f socket)

let read_with_wait_for ?(received = "") (socket : Liq_http.socket) =
  let buf = Bytes.create 1024 in
  let received =
    let buffer = Buffer.create (String.length request) in
    Buffer.add_string buffer received;
    buffer
  in
  while Buffer.length received < String.length request do
    socket#wait_for `Read read_timeout;
    let n = socket#read buf 0 (Bytes.length buf) in
    if n <= 0 then
      fail "connection closed after %d bytes" (Buffer.length received);
    Buffer.add_subbytes received buf 0 n
  done;
  Buffer.contents received

let wait_until ~what fired =
  let deadline = Unix.gettimeofday () +. (2. *. read_timeout) in
  while not (Atomic.get fired) do
    if Unix.gettimeofday () > deadline then fail "%s never fired" what;
    Thread.delay 0.05
  done

(* [socket.read.wait] is asked once the first read has left the rest of the
   record buffered. *)
let read_with_lang_wait (socket : Liq_http.socket) =
  let buf = Bytes.create 1024 in
  socket#wait_for `Read read_timeout;
  let n = socket#read buf 0 (Bytes.length buf) in
  let fired = Atomic.make false in
  let wait =
    Value.invoke
      (Value.invoke
         (Liquidsoap_builtins.Builtins_socket.Socket_value.to_value socket)
         "read")
      "wait"
  in
  ignore
    (Lang.apply wait
       [
         ( "",
           Lang.val_fun [] (fun _ ->
               Atomic.set fired true;
               Lang.unit) );
       ]);
  wait_until ~what:"socket.read.wait" fired;
  read_with_wait_for ~received:(Bytes.sub_string buf 0 n) socket

let read_with_duppy scheduler socket =
  let module Io = Harbor.Http_transport.Io in
  let result = Atomic.make None in
  Duppy.Task.add scheduler
    {
      Duppy.Task.priority = ();
      events = [`Delay 0.];
      handler =
        (fun _ ->
          Duppy.run (fun () ->
              let h = Io.handle scheduler socket in
              Atomic.set result
                (Some
                   (try
                      Ok
                        (Io.read ~timeout:read_timeout ~priority:() h
                           (Io.Split "\r\n\r\n"))
                    with exn -> Error exn)));
          []);
    };
  let deadline = Unix.gettimeofday () +. (2. *. read_timeout) in
  let rec wait () =
    match Atomic.get result with
      | Some (Ok headers) -> headers ^ "\r\n\r\n"
      | Some (Error exn) ->
          fail "duppy read failed: %s" (Printexc.to_string exn)
      | None when Unix.gettimeofday () > deadline -> fail "duppy read hung"
      | None ->
          Thread.delay 0.05;
          wait ()
  in
  wait ()

let check ~name transport scheduler =
  List.iter
    (fun (reader, read) ->
      let received = with_connection transport read in
      if received <> request then
        fail "%s/%s: received %d bytes, expected %d" name reader
          (String.length received) (String.length request);
      Printf.printf "%s/%s: read a %d-byte request\n%!" name reader
        (String.length request))
    [
      ("wait_for", fun socket -> read_with_wait_for socket);
      ("duppy", read_with_duppy scheduler);
      ("socket.read.wait", read_with_lang_wait);
    ]

let () =
  let certificate, key =
    match Sys.argv with
      | [| _; certificate; key |] -> (certificate, key)
      | _ -> fail "usage: %s <certificate> <key>" Sys.argv.(0)
  in
  (* As in the liquidsoap binary: a close_notify sent after the peer left is an
     EPIPE, not a signal. *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  Scheduler.start ();
  let scheduler = Duppy.create () in
  Duppy.start ~pool:(`Domains 2) scheduler;
  let ssl =
    Liquidsoap_ssl.transport ~min_protocol:None ~max_protocol:None ~read_timeout
      ~write_timeout:read_timeout
      ~server_context:
        (Liquidsoap_ssl.server_context ~min_protocol:None ~max_protocol:None
           ~password:None
           ~certificate:(fun () -> certificate)
           ~key:(fun () -> Some key))
      ~certificate:(fun () -> certificate)
      ()
  in
  let tls =
    Liquidsoap_tls.transport ~read_timeout ~write_timeout:read_timeout
      ~server_config:
        (Liquidsoap_tls.server_config
           ~certificate:(fun () -> certificate)
           ~key:(fun () -> Some key)
           ~client_certificate:(fun () -> None))
      ~certificate:(fun () -> certificate)
      ~client_certificate:(fun () -> None)
      ~client_key:(fun () -> key)
      ()
  in
  check ~name:"ssl" ssl scheduler;
  check ~name:"tls" tls scheduler;
  Duppy.stop scheduler;
  Tutils.shutdown 0
