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

(* [stretch] converts the content of a frame between two positions and [drain]
   returns what is still held of a track. *)
type stretcher = {
  stretch :
    ratio:float -> start:int -> stop:int -> Content.data -> Content.data;
  drain : unit -> Content.data;
}

let pcm_stretcher channels =
  let converter = Audio_converter.Samplerate.create channels in
  let stretch ~ratio ~start ~stop content =
    let offset = Frame_settings.audio_of_main start in
    let length = Frame_settings.audio_of_main stop - offset in
    let pcm, offset, length =
      Audio_converter.Samplerate.resample converter ratio
        (Content.Audio.get_data content)
        offset length
    in
    Content.Audio.lift_data
      ~offset:(Frame_settings.main_of_audio offset)
      ~length:(Frame_settings.main_of_audio length)
      pcm
  in
  let drain () =
    Content.Audio.lift_data (Audio_converter.Samplerate.drain converter)
  in
  { stretch; drain }

let audio_stretcher format =
  pcm_stretcher (Content.Audio.channels_of_format format)

(* What a samplerate converter returns and holds depends on the lengths and
   ratios it is given, not on the samples. Stretching silence along with the
   images gives them the exact length of an audio track, at any ratio. *)
let video_stretcher format =
  let params = Content.Video.get_params format in
  let silence = pcm_stretcher 1 in
  let video ~length data =
    Content.Video.lift_data { Content.Video.length; params; data }
  in
  let stretch ~ratio ~start ~stop content =
    let length =
      Content.length
        (silence.stretch ~ratio ~start ~stop
           (Content.Audio.lift_data
              (Audio.create 1 (Frame_settings.audio_of_main stop))))
    in
    let images =
      List.filter_map
        (fun (pos, image) ->
          if start <= pos && pos < stop then
            Some ((pos - start) * length / (stop - start), image)
          else None)
        (Content.Video.get_data content).Content.Video.data
    in
    video ~length images
  in
  let drain () = video ~length:(Content.length (silence.drain ())) [] in
  { stretch; drain }

(* Tracks stretched together stay in sync only if they use the same ratio: a
   getter may change between two calls, so it is read once per child tick. *)
let ratio_by_tick ratio =
  let last = ref None in
  fun clock ->
    let tick = Clock.ticks clock in
    match !last with
      | Some (last_tick, ratio) when tick <> None && last_tick = tick -> ratio
      | _ ->
          let ratio = ratio () in
          last := Some (tick, ratio);
          ratio

class resample ~field ~stretcher ~ratio source =
  let source_val = Lang.source source in
  (* The child buffer can only be read up to the end of its shortest track, so
     this operator has no other track than its own. *)
  let track_t = Lang.univ_t () in
  let frame_t () =
    Lang.frame_t (Lang.univ_t ())
      (Frame.Fields.add field track_t Frame.Fields.empty)
  in
  object (self)
    inherit operator ~name:"stretch" []

    inherit
      Child_support.base
        ~child_frame_type:(frame_t ()) ~check_self_sync:true source_val as super

    initializer Typing.(self#frame_type <: frame_t ())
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
          (float (rem + Generator.length self#child_buffer)
          *. ratio self#child_clock)

    method private can_generate_frame = self#child_is_ready
    val mutable current_stretcher = None
    method private stretcher = Option.get current_stretcher

    initializer
      self#on_wake_up (fun () ->
          current_stretcher <-
            Some (stretcher (Frame.Fields.find field self#content_type));
          self#child#set_process_frame (fun generator -> function
            | `Frame frame -> self#process_frame generator frame
            | `Flush -> ());
          self#child#set_on_track_end (fun () ->
              self#end_track self#child_buffer))

    method private end_track generator =
      Generator.put generator field (self#stretcher.drain ())

    method private process_segment ~ratio generator frame start stop =
      let origin = Generator.length generator in
      List.iter
        (fun (pos, m) ->
          if start <= pos && pos < stop then (
            let pos = origin + int_of_float (float (pos - start) *. ratio) in
            Generator.add_metadata ~pos generator m))
        (Frame.get_all_metadata frame);
      (* Given no sample, a converter would return what it holds. *)
      if Frame_settings.audio_of_main start < Frame_settings.audio_of_main stop
      then
        Generator.put generator field
          (self#stretcher.stretch ~ratio ~start ~stop (Frame.get frame field))

    method private process_frame generator frame =
      Child_support.process_tracks generator frame
        ~segment:
          (self#process_segment ~ratio:(ratio self#child_clock) generator frame)
        ~end_track:(fun () -> self#end_track generator)

    (* When the buffer holds the end of the track, the stretcher holds the start
       of the next one, which is kept. *)
    method! abort_track =
      if Generator.remaining self#child_buffer <= 0 then
        Option.iter
          (fun stretcher -> ignore (stretcher.drain ()))
          current_stretcher;
      super#abort_track

    method private generate_frame = self#child_get_frame ()
  end

let ratio_proto =
  ( "ratio",
    Lang.getter_t Lang.float_t,
    None,
    Some "A value higher than 1 means slowing down." )

let to_ratio p = ratio_by_tick (Lang.to_float_getter (List.assoc "ratio" p))

let add_track_stretch ~base ~category ~descr ~stretcher return_t =
  ignore
    (Lang.add_track_operator ~base "stretch" (* TODO better name *)
       [ratio_proto; ("", return_t, None, None)]
       ~return_t ~category ~descr
       (fun p ->
         let field, source = Lang.to_track (List.assoc "" p) in
         (field, new resample ~field ~stretcher ~ratio:(to_ratio p) source)))

let () =
  add_track_stretch ~base:Modules.track_audio ~category:`Audio
    ~descr:
      "Slow down or accelerate an audio stream by stretching (sounds lower) or \
       squeezing it (sounds higher)."
    ~stretcher:audio_stretcher (Format_type.audio ());
  add_track_stretch ~base:Modules.track_video ~category:`Video
    ~descr:
      "Slow down or accelerate a video stream. The result has the exact length \
       of an audio track going through `track.audio.stretch` with the same \
       ratio."
    ~stretcher:video_stretcher (Format_type.video ())

let stretch_track ~ratio source (field, format) =
  let stretch stretcher source =
    (new resample ~field ~stretcher ~ratio source :> Source.source)
  in
  if Content.Video.is_format format then stretch video_stretcher source
  else (
    let { Track_map.decode; encode } = Track_map.pcm_converters ~field format in
    encode (stretch audio_stretcher (decode source)))

let _ =
  let return_t = Lang.internal_tracks_t () in
  Lang.add_operator "stretch"
    [ratio_proto; ("", Lang.source_t return_t, None, None)]
    ~return_t ~category:`Audio
    ~descr:
      "Slow down or accelerate a stream by stretching (sounds lower) or \
       squeezing it (sounds higher). All its tracks stay in sync."
    (fun p ->
      let source = Lang.to_source (List.assoc "" p) in
      let ratio = to_ratio p in
      let tracks =
        List.map
          (fun (field, format) ->
            (field, stretch_track ~ratio source (field, format)))
          (Frame.Fields.bindings source#content_type)
      in
      Muxer.mux_tracks tracks)
