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

open Source

(* Samples are converted as floats, whatever the format of their track. *)
let add_converter field format converters =
  let add channels decode encode =
    let converter = Audio_converter.Samplerate.create (channels format) in
    Frame.Fields.add field (converter, decode, encode) converters
  in
  if Content.Audio.is_format format then
    add Content.Audio.channels_of_format Fun.id Fun.id
  else if Content_pcm_s16.is_format format then
    add Content_pcm_s16.channels_of_format Track_map.from_pcm_s16
      Track_map.to_pcm_s16
  else if Content_pcm_f32.is_format format then
    add Content_pcm_f32.channels_of_format Track_map.from_pcm_f32
      Track_map.to_pcm_f32
  else converters

class resample ~field ~ratio source =
  let source_val = Lang.source source in
  object (self)
    inherit operator ~name:"stretch" []
    inherit Child_support.base ~check_self_sync:true source_val as super
    method private self_sync = source#cached_self_sync
    method fallible = source#fallible

    method! seek len =
      let glen = min (Generator.length self#child_buffer) len in
      Generator.truncate self#child_buffer glen;
      (if glen < len then source#seek (len - glen) else 0) + glen

    method effective_source = (self :> Source.source)

    method private compute_remaining =
      let rem = source#remaining in
      if rem = -1 then rem
      else
        int_of_float
          (float (rem + Generator.length self#child_buffer) *. ratio ())

    method private can_generate_frame = self#child_is_ready

    (* One for each audio track. *)
    val mutable converters = Frame.Fields.empty

    initializer
      self#on_wake_up (fun () ->
          converters <-
            Frame.Fields.fold add_converter self#content_type Frame.Fields.empty;
          self#child#set_process_frame (fun generator -> function
            | `Frame frame -> self#process_frame generator frame
            | `Flush -> ());
          self#child#set_on_track_end (fun () ->
              self#end_track self#child_buffer))

    (* Every track gets the length of the resampled audio: the buffer can only be
       read up to the end of its shortest track. [images] returns the images of
       a video track for that length. *)
    method private put ?(images = fun _ _ -> []) generator audio =
      let length = Content.length (Frame.Fields.find field audio) in
      Frame.Fields.iter
        (fun f content ->
          let format = Content.format content in
          Generator.put generator f
            (match Frame.Fields.find_opt f audio with
              | Some data -> data
              | None when Content.Video.is_format format ->
                  let params = Content.Video.get_params format in
                  let data = images f length in
                  Content.Video.lift_data { Content.Video.length; params; data }
              | None -> Content.make ~length format))
        (Generator.peek_media generator)

    method private end_track generator =
      self#put generator
        (Frame.Fields.map
           (fun (converter, _, encode) ->
             let tail = Audio_converter.Samplerate.drain converter in
             encode (Content.Audio.lift_data tail))
           converters)

    method private process_segment ~ratio generator frame start stop =
      let origin = Generator.length generator in
      List.iter
        (fun (pos, m) ->
          if start <= pos && pos < stop then (
            let pos = origin + int_of_float (float (pos - start) *. ratio) in
            Generator.add_metadata ~pos generator m))
        (Frame.get_all_metadata frame);
      let offset = Frame_settings.audio_of_main start in
      let length = Frame_settings.audio_of_main stop - offset in
      if length > 0 then (
        let audio =
          Frame.Fields.mapi
            (fun f (converter, decode, encode) ->
              let data = Content.Audio.get_data (decode (Frame.get frame f)) in
              let pcm, offset, length =
                Audio_converter.Samplerate.resample converter ratio data offset
                  length
              in
              encode
                (Content.Audio.lift_data
                   ~offset:(Frame_settings.main_of_audio offset)
                   ~length:(Frame_settings.main_of_audio length)
                   pcm))
            converters
        in
        (* Images move with the audio around them. Reading a frame repeats or
           skips one where needed. *)
        let images f length =
          List.filter_map
            (fun (pos, img) ->
              if start <= pos && pos < stop then
                Some ((pos - start) * length / (stop - start), img)
              else None)
            (VFrame.data ~field:f frame).Content.Video.data
        in
        self#put ~images generator audio)

    method private process_frame generator frame =
      Child_support.process_tracks generator frame
        ~segment:(self#process_segment ~ratio:(ratio ()) generator frame)
        ~end_track:(fun () -> self#end_track generator)

    (* When the buffer holds the end of the track, the converter holds the start
       of the next one, which is kept. *)
    method! abort_track =
      if Generator.remaining self#child_buffer <= 0 then
        Frame.Fields.iter
          (fun _ (converter, _, _) ->
            ignore (Audio_converter.Samplerate.drain converter))
          converters;
      super#abort_track

    method private generate_frame = self#child_get_frame ()
  end

let _ =
  let return_t = Format_type.audio () in
  Lang.add_track_operator ~base:Modules.track_audio
    "stretch" (* TODO better name *)
    [
      ( "ratio",
        Lang.getter_t Lang.float_t,
        None,
        Some "A value higher than 1 means slowing down." );
      ("", return_t, None, None);
    ]
    ~return_t ~category:`Audio
    ~descr:
      "Slow down or accelerate an audio stream by stretching (sounds lower) or \
       squeezing it (sounds higher)."
    (fun p ->
      let f v = List.assoc v p in
      let field, src = Lang.to_track (f "") in
      let ratio = Lang.to_float_getter (f "ratio") in
      (field, (new resample ~field ~ratio src :> Source.source)))

let _ =
  let return_t =
    Lang.frame_t
      (Lang.internal_tracks_t ())
      (Frame.Fields.make ~audio:(Format_type.audio ()) ())
  in
  Lang.add_operator "stretch"
    [
      ( "ratio",
        Lang.getter_t Lang.float_t,
        None,
        Some "A value higher than 1 means slowing down." );
      ("", Lang.source_t return_t, None, None);
    ]
    ~return_t ~category:`Audio
    ~descr:
      "Slow down or accelerate a stream by stretching (sounds lower) or \
       squeezing it (sounds higher). Video, if any, stays in sync with the \
       audio."
    (fun p ->
      let f v = List.assoc v p in
      let ratio = Lang.to_float_getter (f "ratio") in
      new resample ~field:Frame.Fields.audio ~ratio (Lang.to_source (f "")))
