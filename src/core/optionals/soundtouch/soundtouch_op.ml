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
open Source

class soundtouch source_val rate tempo pitch =
  let source = Lang.to_source source_val in
  let write_frame_ref = ref (fun _ -> ()) in
  let consumer =
    new Producer_consumer.consumer
      ~write_frame:(fun _ frame -> !write_frame_ref frame)
      ~name:"soundtouch.consumer" ~source:source_val ()
  in
  let () =
    Typing.(consumer#frame_type <: source#frame_type);
    Typing.(source#frame_type <: consumer#frame_type)
  in
  object (self)
    inherit operator ~name:"soundtouch" []
    inherit Child_support.base ~check_self_sync:true [source_val]
    val mutable st = None
    method fallible = source#fallible
    method self_sync = source#self_sync

    method private can_generate_frame =
      0 < Generator.length self#buffer || source#is_ready

    method effective_source = source#effective_source
    method remaining = -1

    (* A skip comes from any thread while soundtouch is only used from the
       streaming one, which applies it before reading what follows. The mark
       comes from the source. *)
    val pending_abort_track = Atomic.make false

    method abort_track =
      Atomic.set pending_abort_track true;
      source#abort_track

    (* Metadata of audio that soundtouch still held is dropped with it. *)
    method private apply_abort_track =
      if Atomic.exchange pending_abort_track false then (
        self#reset_processor;
        let length = Generator.length self#buffer in
        let metadata = Generator.get_field self#buffer Frame.Fields.metadata in
        Content.Metadata.set_data metadata
          (List.filter
             (fun (pos, _) -> pos < length)
             (Content.Metadata.get_data metadata)))

    method private write_frame =
      function `Frame databuf -> self#process_frame databuf | `Flush -> ()

    (* Output samples soundtouch still owes for what it was fed. *)
    val mutable pending = 0.

    method private reset_processor =
      Option.iter Soundtouch.clear st;
      pending <- 0.

    method private receive =
      let st = Option.get st in
      let available = Soundtouch.get_available_samples st in
      if available > 0 then (
        let buf = Audio.create self#audio_channels available in
        ignore (Soundtouch.get_samples_ni st buf 0 available);
        pending <- pending -. float available;
        Generator.put self#buffer Frame.Fields.audio
          (Content.Audio.lift_data buf))

    (* Flushing leaves its padding in soundtouch's count of expected samples,
       hence the reset. *)
    method private end_track =
      Soundtouch.flush (Option.get st);
      self#receive;
      self#reset_processor

    method private process_segment ~ratio databuf start stop =
      let offset = Frame.audio_of_main start in
      let length = Frame.audio_of_main stop - offset in
      let origin =
        float (Generator.length self#buffer)
        +. (pending *. float (Frame.main_of_audio 1))
      in
      List.iter
        (fun (pos, m) ->
          if start <= pos && pos < stop then (
            let pos = int_of_float (origin +. (float (pos - start) /. ratio)) in
            Generator.add_metadata ~pos self#buffer m))
        (Frame.get_all_metadata databuf);
      Soundtouch.put_samples_ni (Option.get st) (AFrame.pcm databuf) offset
        length;
      pending <- pending +. (float length /. ratio);
      self#receive

    (* Each track is processed on its own, so that its mark lands where its
       audio ends. *)
    method process_frame databuf =
      self#apply_abort_track;
      let st = Option.get st in
      let rate = rate () and tempo = tempo () in
      Soundtouch.set_rate st rate;
      Soundtouch.set_tempo st tempo;
      Soundtouch.set_pitch st (pitch ());
      let process = self#process_segment ~ratio:(rate *. tempo) databuf in
      let last_mark =
        List.fold_left
          (fun start mark ->
            process start mark;
            self#end_track;
            Generator.add_track_mark self#buffer;
            mark)
          0
          (List.sort_uniq compare (Frame.track_marks databuf))
      in
      process last_mark (Frame.position databuf)

    method private generate_frame =
      self#apply_abort_track;
      let size = Lazy.force Frame.size in
      consumer#set_output_enabled true;
      while Generator.length self#buffer < size && source#is_ready do
        self#child_tick
      done;
      consumer#set_output_enabled false;
      if not source#is_ready then self#end_track;
      Generator.slice self#buffer size

    initializer
      self#on_wake_up (fun () ->
          st <-
            Some
              (Soundtouch.make self#audio_channels
                 (Lazy.force Frame.audio_rate));
          self#reset_processor;
          self#log#important "Using soundtouch %s."
            (Soundtouch.get_version_string (Option.get st));
          write_frame_ref := self#write_frame)
  end

let _ =
  (* TODO: could we keep the video in some cases? *)
  let return_t =
    Lang.frame_t (Lang.univ_t ())
      (Frame.Fields.make ~audio:(Format_type.audio ()) ())
  in
  Lang.add_operator "soundtouch"
    [
      ("rate", Lang.getter_t Lang.float_t, Some (Lang.float 1.0), None);
      ("tempo", Lang.getter_t Lang.float_t, Some (Lang.float 1.0), None);
      ("pitch", Lang.getter_t Lang.float_t, Some (Lang.float 1.0), None);
      ("", Lang.source_t return_t, None, None);
    ]
    ~category:`Audio ~return_t
    ~descr:"Change the rate, the tempo or the pitch of the sound."
    ~flags:[`Experimental]
    (fun p ->
      let f v = List.assoc v p in
      let rate = Lang.to_float_getter (f "rate") in
      let tempo = Lang.to_float_getter (f "tempo") in
      let pitch = Lang.to_float_getter (f "pitch") in
      let s = f "" in
      (new soundtouch s rate tempo pitch :> Source.source))
