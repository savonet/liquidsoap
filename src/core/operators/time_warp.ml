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

open Mm

(* The consumer is attached to its clock only while the producer is up, so an
   unread buffer releases its source and lets that clock stop. [set_read false]
   drops what was buffered, which would be stale when the buffer is read again,
   and what a tick of the consumer's clock still in progress sends after it. *)
let attach_while_read ~(producer : Source.source) ~set_read
    (consumer : Source.source) =
  let detach () = Clock.detach consumer#clock (consumer :> Clock.source) in
  detach ();
  producer#on_wake_up (fun () ->
      set_read true;
      Clock.reattach consumer#clock (consumer :> Clock.source);
      ignore (Clock.start_pass ()));
  producer#on_sleep (fun () ->
      detach ();
      set_read false)

(** Create a buffer between two clocks.

    This creates an active operator in the inner clock (the action consists in
    filling the buffer) but it does not create or force in any way the clock
    that's going to animate it.

    We actually create two sources, to avoid the mess of having a same source
    belonging to one clock but being animated by another. This makes it possible
    to have the inner clock stop and shutdown the source that feeds the buffer,
    without disturbing the other clock in which the buffer-consumer will still
    behave OK (except obviously that the buffer will empty). *)
module Buffer = struct
  (* The kind of value shared by a producer and a consumer. *)
  type control = {
    lock : Mutex_utils.state;
    generator : Generator.t Lazy.Mutexed.t;
    mutable buffering : bool;
    mutable abort : bool;
    mutable being_read : bool;
  }

  let[@inline always] proceed control f =
    Mutex_utils.atomic_lock ~state:control.lock f ()

  (** The source which produces data by reading the buffer. *)
  class producer ~id ~add_track_mark ~replay_meta c =
    object (self)
      inherit Source.source ~name:id ()
      val mutable cur_meta : Frame.metadata option = None
      val mutable is_buffering = true
      method private self_sync = (`Static, None)
      method fallible = true

      method private compute_remaining =
        proceed c (fun () ->
            Generator.remaining (Lazy.Mutexed.force c.generator))

      method private can_generate_frame =
        proceed c (fun () ->
            is_buffering <- c.buffering;
            not is_buffering)

      method! seek len =
        let len = min (Generator.length (Lazy.Mutexed.force c.generator)) len in
        Generator.truncate (Lazy.Mutexed.force c.generator) len;
        len

      method effective_source = (self :> Source.source)
      method buffer_length = Generator.length (Lazy.Mutexed.force c.generator)

      (* Returns true if metadata should be replayed. *)
      method private save_metadata frame =
        let new_meta =
          match
            List.fold_left
              (function
                | None -> fun (p, m) -> Some (p, m)
                | Some (curp, curm) ->
                    fun (p, m) ->
                      Some (if p >= curp then (p, m) else (curp, curm)))
              (match cur_meta with None -> None | Some m -> Some (-1, m))
              (Frame.get_all_metadata frame)
          with
            | None -> None
            | Some (_, m) -> Some m
        in
        if cur_meta = new_meta then true
        else (
          cur_meta <- new_meta;
          false)

      method private replay_metadata frame =
        match cur_meta with
          | None -> frame
          | Some m -> Frame.add_metadata frame 0 m

      method private generate_frame =
        proceed c (fun () ->
            assert (not c.buffering);
            let was_buffering = is_buffering in
            is_buffering <- false;
            let frame =
              Generator.slice
                (Lazy.Mutexed.force c.generator)
                (Lazy.Mutexed.force Frame.size)
            in
            if
              Frame.is_partial frame
              && Generator.length (Lazy.Mutexed.force c.generator) = 0
            then (
              self#log#important "Buffer emptied, start buffering...";
              c.buffering <- true);
            let frame =
              if was_buffering && add_track_mark then
                Frame.add_track_mark frame 0
              else frame
            in
            if self#save_metadata frame && was_buffering && replay_meta then
              self#replay_metadata frame
            else frame)

      method abort_track = proceed c (fun () -> c.abort <- true)
    end

  class consumer ~id ~autostart ~infallible ~pre_buffer ~max_buffer source_val c
    =
    let prebuf = Frame.main_of_seconds pre_buffer in
    let maxbuf = Frame.main_of_seconds max_buffer in
    let source = Lang.to_source source_val in
    object
      inherit
        Output.output
          ~output_kind:id ~infallible ~register_telnet:false source_val
            autostart

      method! reset = ()
      method start = ()
      method stop = ()
      method private self_sync = source#cached_self_sync
      val source = Lang.to_source source_val

      method send_frame frame =
        proceed c (fun () ->
            if c.being_read then (
              if c.abort then (
                c.abort <- false;
                source#abort_track);
              Generator.append (Lazy.Mutexed.force c.generator) frame;
              if Generator.length (Lazy.Mutexed.force c.generator) > prebuf then (
                c.buffering <- false;
                if Generator.length (Lazy.Mutexed.force c.generator) > maxbuf
                then
                  Generator.truncate
                    (Lazy.Mutexed.force c.generator)
                    (Generator.length (Lazy.Mutexed.force c.generator) - maxbuf))))
    end

  let create ~id ~autostart ~infallible ~pre_buffer ~max_buffer ~add_track_mark
      ~replay_meta source_val =
    let control =
      {
        generator =
          Lazy.Mutexed.from_fun (fun () ->
              Generator.create (Lang.to_source source_val)#content_type);
        lock = Mutex_utils.mk_state ();
        buffering = true;
        abort = false;
        being_read = false;
      }
    in
    let consumer =
      new consumer
        ~id:(Printf.sprintf "%s.consumer" id)
        ~autostart ~infallible source_val ~pre_buffer ~max_buffer control
    in
    let producer =
      new producer
        ~id:(Printf.sprintf "%s.producer" id)
        ~add_track_mark ~replay_meta control
    in
    let set_read being_read =
      proceed control (fun () ->
          control.being_read <- being_read;
          if not being_read then (
            Generator.clear (Lazy.Mutexed.force control.generator);
            control.buffering <- true))
    in
    attach_while_read
      ~producer:(producer :> Source.source)
      ~set_read
      (consumer :> Source.source);
    producer
end

let buffer =
  let frame_t = Lang.frame_t (Lang.univ_t ()) Frame.Fields.empty in
  Lang.add_operator "buffer"
    ([
       ( "fallible",
         Lang.bool_t,
         Some (Lang.bool true),
         Some "Allow the child source to fail." );
     ]
    @ List.filter (fun (lbl, _, _, _) -> lbl <> "fallible") Output.proto
    @ [
        ( "buffer",
          Lang.float_t,
          Some (Lang.float 1.),
          Some "Amount of data to pre-buffer, in seconds." );
        ( "replay_metadata",
          Lang.bool_t,
          Some (Lang.bool true),
          Some
            "Replay the last metadata when the buffer becomes available again."
        );
        ( "add_track_mark",
          Lang.bool_t,
          Some (Lang.bool true),
          Some "Insert a track mark when the buffer becomes available again." );
        ( "max",
          Lang.float_t,
          Some (Lang.float 10.),
          Some "Maximum amount of buffered data, in seconds." );
        ("", Lang.source_t frame_t, None, None);
      ])
    ~return_t:frame_t ~category:`Liquidsoap
    ~meth:
      [
        {
          Lang.name = "buffer_length";
          scheme = ([], Lang.fun_t [] Lang.int_t);
          descr = "Buffer length, in main ticks";
          value = (fun s -> Lang.val_fun [] (fun _ -> Lang.int s#buffer_length));
        };
      ]
    ~descr:"Create a buffer between two different clocks."
    (fun p ->
      let id =
        Lang.to_default_option ~default:"buffer" Lang.to_string
          (List.assoc "id" p)
      in
      let replay_meta = Lang.to_bool (List.assoc "replay_metadata" p) in
      let add_track_mark = Lang.to_bool (List.assoc "add_track_mark" p) in
      let infallible = not (Lang.to_bool (List.assoc "fallible" p)) in
      let autostart = Lang.to_bool (List.assoc "start" p) in
      let s = List.assoc "" p in
      let pre_buffer = Lang.to_float (List.assoc "buffer" p) in
      let max_buffer = Lang.to_float (List.assoc "max" p) in
      let max_buffer = max max_buffer (pre_buffer *. 1.1) in
      Buffer.create ~id ~infallible ~autostart ~pre_buffer ~replay_meta
        ~add_track_mark ~max_buffer s)

module AdaptativeBuffer = struct
  (** Ringbuffers where number of channels is fixed on first write. *)
  module RB = struct
    module RB = Audio.Ringbuffer

    type t = {
      size : int; (* size of the ringbuffer (in samples) *)
      mutable rb : RB.t option (* the ringbuffer *);
    }

    let create size = { size; rb = None }
    let read_space r = match r.rb with Some rb -> RB.read_space rb | None -> 0
    let read r buf = RB.read (Option.get r.rb) buf
    let read_advance r n = RB.read_advance (Option.get r.rb) n

    let write_space r =
      match r.rb with Some rb -> RB.write_space rb | None -> r.size

    let rec write r buf =
      match r.rb with
        | Some rb -> RB.write rb buf
        | None ->
            r.rb <- Some (RB.create (Audio.channels buf) r.size);
            write r buf
  end

  (* TODO: also have track_marks and metadata as in generators. *)

  (** The kind of value shared by a producer and a consumer. *)
  type control = {
    lock : Mutex.t;
        (* this mutex must be taken before accessing any other field *)
    rb : RB.t; (* the ringbuffer *)
    mutable rb_length : float;
        (* average length of the ringbuffer, in samples *)
    mutable mg : Generator.t;
    mutable buffering : bool;
        (* when true we are buffering: filling the buffer, but not reading from it *)
    mutable abort : bool; (* whether we asked to abort the current track *)
    mutable being_read : bool;
  }

  let proceed control f = Mutex.protect control.lock f

  (** The source which produces data by reading the buffer. *)
  class producer ~pre_buffer ~averaging ~limit ~resample c =
    let prebuf = float (Frame.audio_of_seconds pre_buffer) in
    (* Nice enough approximation of the factor when the time constant is large
       compared to the frame duration, see
       https://en.wikipedia.org/wiki/Exponential_smoothing#Time_constant *)
    let alpha = AFrame.duration () /. averaging in
    object (self)
      inherit Source.source ~name:"buffer.adaptative.producer" ()
      method effective_source = (self :> Source.source)
      method private self_sync = (`Static, None)
      method fallible = true

      method private compute_remaining =
        proceed c (fun () -> Generator.remaining c.mg)

      method private can_generate_frame = proceed c (fun () -> not c.buffering)
      method ratio = proceed c (fun () -> c.rb_length /. prebuf)

      method buffer_duration =
        proceed c (fun () -> Frame.seconds_of_audio (RB.read_space c.rb))

      method buffer_estimated_duration =
        proceed c (fun () -> Frame.seconds_of_audio (int_of_float c.rb_length))

      val mutable converter = None

      initializer
        self#on_wake_up (fun () ->
            if resample then
              converter <-
                Some (Audio_converter.Samplerate.create self#audio_channels))

      method private generate_frame =
        proceed c (fun () ->
            assert (not c.buffering);

            (* Update the average length of the ringbuffer (with a damping
               coefficient in order not to be too sensitive to quick local
               variations). We use exponential smoothing here:
               https://en.wikipedia.org/wiki/Exponential_smoothing *)
            c.rb_length <-
              ((1. -. alpha) *. c.rb_length)
              +. (alpha *. float (RB.read_space c.rb));

            (* Limit estimation *)
            c.rb_length <- min c.rb_length (prebuf *. limit);
            c.rb_length <- max c.rb_length (prebuf /. limit);

            (* Fill dlen samples of dst using slen samples of the ringbuffer. *)
            let fill dst dofs dlen slen =
              (* TODO: when the RB is low on space we'd better not fill the whole
                 frame *)
              let slen = min slen (RB.read_space c.rb) in
              if slen > 0 then (
                match converter with
                  | Some converter ->
                      let src = Audio.create self#audio_channels slen in
                      RB.read c.rb src;
                      let ratio = float dlen /. float slen in
                      let buf, off, len =
                        Audio_converter.Samplerate.resample converter ratio src
                          0 slen
                      in
                      if len <> dlen then
                        self#log#debug
                          "Unexpected length after resampling: %d instead of %d"
                          len dlen;
                      let len = min len dlen in
                      Audio.blit buf off dst dofs len;
                      (* In case we are too short, duplicate samples. *)
                      if len > 0 then
                        for i = dofs + len to dofs + dlen - 1 do
                          for c = 0 to Array.length dst - 1 do
                            dst.(c).(i) <- dst.(c).(len - 1)
                          done
                        done
                  | None ->
                      let src = Audio.create self#audio_channels slen in
                      RB.read c.rb src;
                      if slen = dlen then Audio.blit src 0 dst dofs slen
                      else
                        (* TODO: we could do better than nearest interpolation. However,
                           for slight adaptations the difference should not really be
                           audible. *)
                        for c = 0 to self#audio_channels - 1 do
                          let srcc = src.(c) in
                          let dstc = dst.(c) in
                          for i = 0 to dlen - 1 do
                            let x = srcc.(i * slen / dlen) in
                            dstc.(i + dofs) <- x
                          done
                        done)
            in
            (* We scale the reading so that the buffer always approximately
               contains prebuf data. *)
            let scaling = c.rb_length /. prebuf in
            let scale n = int_of_float (float n *. scaling) in
            let unscale n = int_of_float (float n /. scaling) in
            let length = Lazy.Mutexed.force Frame.size in
            let frame = Frame.create ~length self#content_type in
            let alen = Frame.audio_of_main length in
            let buf =
              Content.Audio.get_data (Frame.get frame Frame.Fields.audio)
            in
            let salen = scale alen in
            fill buf 0 alen salen;
            let frame =
              Frame.set_data frame Frame.Fields.audio Content.Audio.lift_data
                buf
            in

            (* self#log#debug "filled %d from %d (x %f)" len ofs scaling; *)

            (* Fill in metadata and track mark *)
            let content = Generator.slice c.mg (scale length) in
            let frame =
              List.fold_left
                (fun frame (pos, m) -> Frame.add_metadata frame (unscale pos) m)
                frame
                (Frame.get_all_metadata content)
            in
            let frame =
              match Frame.track_marks content with
                | p :: _ -> Frame.add_track_mark frame (unscale p)
                | _ -> frame
            in

            (* If there is no data left, we should buffer again. *)
            if RB.read_space c.rb = 0 then (
              self#log#important "Buffer emptied, start buffering...";
              self#log#debug "Current scaling factor is x%f." scaling;
              Generator.clear c.mg;
              c.buffering <- true);

            frame)

      method abort_track = proceed c (fun () -> c.abort <- true)
    end

  class consumer ~autostart ~infallible ~pre_buffer ~reset source_val c =
    let prebuf = Frame.audio_of_seconds pre_buffer in
    let source = Lang.to_source source_val in
    object (self)
      inherit
        Output.output
          ~output_kind:"buffer" ~register_telnet:false
            ~name:"buffer.adaptative.consumer" ~infallible source_val autostart

      method! reset = ()
      method start = ()
      method stop = ()
      method private self_sync = source#cached_self_sync
      val source = Lang.to_source source_val

      method send_frame frame =
        proceed c (fun () ->
            if c.being_read then (
              if c.abort then (
                c.abort <- false;
                source#abort_track);
              let len = AFrame.position frame in
              let buf = AFrame.pcm frame in
              if RB.write_space c.rb < len then (
                (* Not enough write space, let's drop a frame. *)
                self#log#important "Buffer full, dropping a frame.";
                RB.read_advance c.rb len;
                Generator.truncate c.mg (Frame.main_of_audio len));
              RB.write c.rb (Audio.sub buf 0 len);
              Generator.append c.mg frame;
              if RB.read_space c.rb > prebuf then (
                if c.buffering && reset then
                  c.rb_length <- float (Frame.audio_of_seconds pre_buffer);
                c.buffering <- false)))
    end

  let create ~autostart ~infallible ~pre_buffer ~max_buffer ~averaging ~limit
      ~reset ~resample source_val =
    let control =
      {
        lock = Mutex.create ();
        rb = RB.create (Frame.audio_of_seconds max_buffer);
        rb_length = float (Frame.audio_of_seconds pre_buffer);
        mg = Generator.create Frame.Fields.empty;
        buffering = true;
        abort = false;
        being_read = false;
      }
    in
    let consumer =
      new consumer ~autostart ~infallible source_val ~pre_buffer ~reset control
    in
    let producer =
      new producer ~pre_buffer ~averaging ~limit ~resample control
    in
    let set_read being_read =
      proceed control (fun () ->
          control.being_read <- being_read;
          if not being_read then (
            let buffered = RB.read_space control.rb in
            if buffered > 0 then RB.read_advance control.rb buffered;
            Generator.clear control.mg;
            control.rb_length <- float (Frame.audio_of_seconds pre_buffer);
            control.buffering <- true))
    in
    attach_while_read
      ~producer:(producer :> Source.source)
      ~set_read
      (consumer :> Source.source);
    producer
end

let _ =
  let frame_t =
    Lang.frame_t (Lang.univ_t ())
      (Frame.Fields.make ~audio:(Format_type.audio ()) ())
  in
  Lang.add_operator ~base:buffer "adaptative"
    (Output.proto
    @ [
        ( "buffer",
          Lang.float_t,
          Some (Lang.float 1.),
          Some "Amount of data to prebuffer, in seconds." );
        ( "max",
          Lang.float_t,
          Some (Lang.float 10.),
          Some "Maximum amount of buffered data, in seconds." );
        ( "averaging",
          Lang.float_t,
          Some (Lang.float 30.),
          Some
            "Length of the buffer averaging, in seconds (the time constant of \
             the smoothing to be precise). The greater this is, the less \
             reactive to local variations we are." );
        ( "limit",
          Lang.float_t,
          Some (Lang.float 1.25),
          Some
            "Maximum acceleration or deceleration factor, ie how fast or slow \
             we can be compared to realtime." );
        ( "reset",
          Lang.bool_t,
          Some (Lang.bool false),
          Some
            "Reset speed estimation to 1 when the source becomes available \
             again (resuming from a buffer underflow)." );
        ( "resample",
          Lang.bool_t,
          Some (Lang.bool true),
          Some "Use proper resampling instead of simply duplicating samples." );
        ("", Lang.source_t frame_t, None, None);
      ])
    ~meth:
      Lang.
        [
          {
            name = "duration";
            scheme = ([], Lang.fun_t [] Lang.float_t);
            descr = "Current buffer duration, in seconds.";
            value =
              (fun s -> Lang.val_fun [] (fun _ -> Lang.float s#buffer_duration));
          };
          {
            name = "estimated";
            scheme = ([], Lang.fun_t [] Lang.float_t);
            descr = "Current smoothed buffer duration, in seconds.";
            value =
              (fun s ->
                Lang.val_fun [] (fun _ ->
                    Lang.float s#buffer_estimated_duration));
          };
          {
            name = "ratio";
            scheme = ([], Lang.fun_t [] Lang.float_t);
            descr = "Get the current scaling ratio.";
            value = (fun s -> Lang.val_fun [] (fun _ -> Lang.float s#ratio));
          };
        ]
    ~return_t:frame_t ~category:`Liquidsoap
    ~descr:
      "Create a buffer between two different clocks. The speed of the output \
       is adapted so that no buffer underrun or overrun occurs. This wonderful \
       behavior has a cost: the pitch of the sound might be changed a little."
    ~flags:[`Experimental]
    (fun p ->
      let infallible = not (Lang.to_bool (List.assoc "fallible" p)) in
      let autostart = Lang.to_bool (List.assoc "start" p) in
      let s = List.assoc "" p in
      let pre_buffer = Lang.to_float (List.assoc "buffer" p) in
      let max_buffer = Lang.to_float (List.assoc "max" p) in
      let averaging = Lang.to_float (List.assoc "averaging" p) in
      let limit = Lang.to_float (List.assoc "limit" p) in
      let limit = if limit < 1. then 1. /. limit else limit in
      let reset = Lang.to_bool (List.assoc "reset" p) in
      let resample = List.assoc "resample" p |> Lang.to_bool in
      let max_buffer = max max_buffer (pre_buffer *. 1.1) in
      AdaptativeBuffer.create ~infallible ~autostart ~pre_buffer ~max_buffer
        ~averaging ~limit ~reset ~resample s)
