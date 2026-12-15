let shutdown = Atomic.make false

let () =
  Lifecycle.before_core_shutdown ~name:"output.url shutdown" (fun () ->
      Atomic.set shutdown true)

type attempt = {
  abort : bool Atomic.t;
  write : Blocking_call.t;
  closing : bool Atomic.t;
}

(* Every state value is freshly allocated, so physical equality of the whole
   state is attempt identity (io.md §11.1). *)
type state =
  [ `Stopped
  | `Connecting of attempt
  | `Connected of attempt * Encoder.encoder
  | `Waiting of Duppy.Time.t
  | `Fatal of exn * Printexc.raw_backtrace ]

(* io.md §11.3: only failures deterministic by construction fail the script,
   and only before the output ever connected. *)
let is_configuration_error = function
  | Error.Invalid_value _ -> true
  | Runtime_error.Runtime_error { kind = "encoder"; _ } -> true
  | _ -> false

class url_output ~url ~format ~format_val ~restart_delay ~timeout ~self_sync p =
  let source_val = Lang.assoc "" 2 p in
  let e f v = f (List.assoc v p) in
  object (self)
    inherit
      [unit] Output.encoded
        ~output_kind:"output.url" ~name:"output.url"
        ~infallible:(not (e Lang.to_bool "fallible"))
        ~register_telnet:(e Lang.to_bool "register_telnet")
        ~autostart:(e Lang.to_bool "start")
        ~export_cover_metadata:(e Lang.to_bool "export_cover_metadata")
        source_val

    val connection : state Atomic.t = Atomic.make `Stopped
    val held : Frame.t Queue.t = Queue.create ()
    val mutable held_length = 0
    val mutable dropped = 0
    val mutable ever_connected = false
    val mutable metadata = Frame.Metadata.Export.empty

    (* The metadata an encoder was built with: a change during the connect is
       sent once connected. *)
    val built_metadata = Atomic.make Frame.Metadata.Export.empty
    val on_error = Callbacks.create ()
    val tls_hint = Opts.tls_hint `Options
    val mutable last_fault_log = None

    (* A failure with no restart stops the output; a failed connect runs on a
       scheduler task, so the streaming thread enacts the stop. *)
    val stop_requested = Atomic.make false
    method register_on_error fn = Callbacks.register on_error fn
    method private self_sync = (`Static, self#source_sync self_sync)

    (* A write waits on the peer, up to [timeout]. *)
    method! blocking_io = true

    (* io.md §3: a write in progress is bounded by [timeout]; the open is not.
       The trailer written at a stop survives a shutdown: only [timeout] bounds
       it. *)
    method private interrupt attempt () =
      Atomic.get attempt.abort
      || (Atomic.get shutdown && not (Atomic.get attempt.closing))
      || Blocking_call.exceeded attempt.write ~timeout

    method private build attempt =
      let format =
        {
          format with
          Liquidsoap_ffmpeg_formats.Encoder_format.output = `Url url;
        }
      in
      let m = metadata in
      Atomic.set built_metadata m;
      Encoder.protect_encoder
        (Instance.create ~interrupt:(self#interrupt attempt) ~tls_hint
           ~pos:(Value.pos format_val) ~name:self#id m format)

    method private start_attempt ~from =
      let attempt =
        {
          abort = Atomic.make false;
          write = Blocking_call.create ();
          closing = Atomic.make false;
        }
      in
      let connecting = `Connecting attempt in
      if Atomic.compare_and_set connection from connecting then
        Scheduler.Task.add
          {
            Scheduler.Task.priority = `Threaded;
            events = [`Delay 0.];
            handler =
              (fun _ ->
                self#connect attempt connecting;
                []);
          }

    method private connect attempt connecting =
      match self#build attempt with
        | encoder ->
            if
              not
                (Atomic.compare_and_set connection connecting
                   (`Connected (attempt, encoder)))
            then ignore (try encoder.Encoder.stop () with _ -> Strings.empty)
            else ever_connected <- true
        | exception exn ->
            let bt = Printexc.get_raw_backtrace () in
            if Atomic.get connection == connecting then
              self#failed ~from:connecting ~bt exn

    (* io.md §3: a shutdown ends a pending call without a fault. *)
    method private failed ~from ~bt exn =
      if Atomic.get shutdown then
        ignore (Atomic.compare_and_set connection from `Stopped)
      else if is_configuration_error exn && not ever_connected then
        ignore (Atomic.compare_and_set connection from (`Fatal (exn, bt)))
      else (
        let next =
          match restart_delay with
            | Some delay -> `Waiting Duppy.Time.(now () + of_seconds delay)
            | None -> `Stopped
        in
        if Atomic.compare_and_set connection from next then (
          let at = Duppy.Time.now () in
          let logged_long_ago =
            match last_fault_log with
              | None -> true
              | Some last ->
                  Duppy.Time.(at - last >= of_seconds Faults.fault_log_interval)
          in
          if logged_long_ago then (
            last_fault_log <- Some at;
            self#log#severe "Error while connecting: %s\n%s"
              (Printexc.to_string exn)
              (Printexc.raw_backtrace_to_string bt);
            Option.iter
              (fun delay ->
                self#log#important "Will try again in %.2f seconds." delay)
              restart_delay);
          let error = Lang.runtime_error_of_exception ~bt ~kind:"output" exn in
          self#run_callbacks ~prepare:ignore on_error (fun fn () -> fn error);
          if restart_delay = None then Atomic.set stop_requested true))

    method private hold frame =
      Queue.push frame held;
      held_length <- held_length + Frame.position frame;
      let limit = Frame.main_of_seconds timeout in
      while held_length > limit && not (Queue.is_empty held) do
        let oldest = Queue.pop held in
        held_length <- held_length - Frame.position oldest;
        dropped <- dropped + Frame.position oldest
      done

    (* An encoder in error releases its container without draining at
       [stop] (encoder.md §1). *)
    method private encode_with ~from attempt encoder frame =
      try
        Blocking_call.run attempt.write (fun () ->
            ignore (encoder.Encoder.encode frame))
      with exn ->
        let bt = Printexc.get_raw_backtrace () in
        (try ignore (encoder.Encoder.stop ()) with _ -> ());
        self#failed ~from ~bt exn

    method private encode frame =
      if Frame.position frame > 0 then (
        match Atomic.get connection with
          | `Fatal (exn, bt) -> Printexc.raise_with_backtrace exn bt
          | `Connected (attempt, encoder) as current ->
              let m = metadata in
              if Atomic.exchange built_metadata m != m then
                self#encode_metadata m;
              if dropped > 0 then (
                self#log#important
                  "Dropped %.2fs of stream while the output was not connected."
                  (Frame.seconds_of_main dropped);
                dropped <- 0);
              Queue.iter
                (fun held_frame ->
                  if Atomic.get connection == current then
                    self#encode_with ~from:current attempt encoder held_frame)
                held;
              Queue.clear held;
              held_length <- 0;
              if Atomic.get connection == current then
                self#encode_with ~from:current attempt encoder frame
          | `Connecting _ -> self#hold frame
          | `Waiting t as current when Duppy.Time.(now () >= t) ->
              self#start_attempt ~from:current;
              self#hold frame
          | `Waiting _ -> dropped <- dropped + Frame.position frame
          | `Stopped ->
              if Atomic.exchange stop_requested false then
                self#transition_to `Stopped)

    method private send () = ()

    method private encode_metadata m =
      metadata <- m;
      match Atomic.get connection with
        | `Connected (attempt, encoder) as current -> (
            Atomic.set built_metadata m;
            try
              Blocking_call.run attempt.write (fun () ->
                  encoder.Encoder.encode_metadata m)
            with exn ->
              let bt = Printexc.get_raw_backtrace () in
              (try ignore (encoder.Encoder.stop ()) with _ -> ());
              self#failed ~from:current ~bt exn)
        | _ -> ()

    method start =
      match Atomic.get connection with
        | `Stopped as from -> self#start_attempt ~from
        | _ -> ()

    method stop =
      let rec go () =
        match Atomic.get connection with
          | `Connected (attempt, encoder) as current ->
              if Atomic.compare_and_set connection current `Stopped then (
                Atomic.set attempt.closing true;
                (try
                   ignore
                     (Blocking_call.run attempt.write (fun () ->
                          encoder.Encoder.stop ()))
                 with exn ->
                   self#log#severe "Error while stopping: %s"
                     (Printexc.to_string exn));
                Atomic.set attempt.abort true)
              else go ()
          | `Connecting attempt as current ->
              if Atomic.compare_and_set connection current `Stopped then
                Atomic.set attempt.abort true
              else go ()
          | (`Waiting _ | `Fatal _) as current ->
              if not (Atomic.compare_and_set connection current `Stopped) then
                go ()
          | `Stopped -> ()
      in
      go ();
      Queue.clear held;
      held_length <- 0

    method! reset = ()
  end

let _ =
  let return_t = Lang.univ_t () in
  Lang.add_operator ~base:Modules.output "url"
    (Output.proto
    @ [
        ( "export_cover_metadata",
          Lang.bool_t,
          Some (Lang.bool false),
          Some "Export cover metadata." );
        ("url", Lang.string_t, None, Some "Output URL, handed to the muxer.");
        ( "restart_delay",
          Lang.nullable_t Lang.float_t,
          Some (Lang.float 2.),
          Some
            "Seconds before a retry after a failure; `null`: the output stops \
             at its first failure." );
        ( "self_sync",
          Lang.bool_t,
          Some (Lang.bool false),
          Some "Declare the output as its clock's sync source." );
        ( "timeout",
          Lang.float_t,
          Some (Lang.float 10.),
          Some
            "Longest a single blocking write may last, in seconds, and the \
             stream time held while connecting." );
        ("", Lang.format_t return_t, None, Some "Encoding format (`%ffmpeg`).");
        ("", Lang.source_t return_t, None, None);
      ])
    ~return_t ~category:`Output ~meth:(Start_stop.meth ())
    ~callbacks:
      (Lang_source.
         [
           {
             name = "on_error";
             params = [];
             descr = "on each connection or streaming failure.";
             arg_t = [(false, "", Lang.error_t)];
             register =
               (fun ~params:_ s f ->
                 s#register_on_error (fun e -> f [("", Lang.error e)]));
           };
         ]
      @ Start_stop.output_callbacks ())
    ~descr:"Encode and send the stream to a URL with FFmpeg."
    (fun p ->
      let format_val = Lang.assoc "" 1 p in
      let format =
        match
          Lang_encoder.output_format ~capabilities:Encoder.live_stream
            format_val
        with
          | Encoder.Ffmpeg format ->
              Instance.for_destination ~capabilities:Encoder.live_stream
                ~file:false format
          | _ ->
              raise
                (Error.Invalid_value
                   ( format_val,
                     "Encoding format does not support output url!",
                     [] ))
      in
      let url_val = List.assoc "url" p in
      let url = Lang.to_string url_val in
      (* A file is output.file's: it opens, names and reopens it. *)
      (match String.index_opt url ':' with
        | Some i
          when i > 1 && String.lowercase_ascii (String.sub url 0 i) <> "file" ->
            ()
        | _ ->
            raise
              (Error.Invalid_value
                 (url_val, "This is not a URL: use output.file for a file", [])));
      new url_output
        ~url ~format ~format_val
        ~restart_delay:
          (Lang.to_valued_option Lang.to_float (List.assoc "restart_delay" p))
        ~timeout:(Lang.to_float (List.assoc "timeout" p))
        ~self_sync:(Lang.to_bool (List.assoc "self_sync" p))
        p)
