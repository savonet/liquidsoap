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

class blank d =
  object (self)
    inherit source ~name:"blank" () as super

    val position : [ `New_track | `Elapsed of int ] Atomic.t =
      Atomic.make `New_track

    val mutable last_duration = None

    method private blank_duration =
      let d = d () in
      if last_duration <> Some d && d = 0. then
        self#log#severe "Duration of `0.` is not supported!";
      last_duration <- Some d;
      d

    (** Remaining time, -1 for infinity. *)
    method private compute_remaining =
      match (Atomic.get position, self#blank_duration) with
        | `New_track, _ -> 0
        | `Elapsed _, d when d < 0. -> -1
        | `Elapsed e, d -> max 0 (Frame.main_of_seconds d - e)

    method fallible = false
    method! endless = d () < 0.
    method private can_generate_frame = true
    method private self_sync = (`Static, None)
    method! seek x = x
    method effective_source = (self :> Source.source)
    method abort_track = Atomic.set position `New_track
    val mutable frame = None

    method private make_frame =
      let length = Lazy.Mutexed.force Frame.size in
      let audio_len = Frame.audio_of_main length in
      Frame.Fields.fold
        (fun field format frame ->
          match format with
            | _ when Content.Audio.is_format format ->
                let data =
                  Content.Audio.get_data (Content.make ~length format)
                in
                Audio.clear data 0 audio_len;
                Frame.set_data frame field Content.Audio.lift_data data
            | _ when Content_pcm_s16.is_format format ->
                let data =
                  Content_pcm_s16.get_data (Content.make ~length format)
                in
                Content_pcm_s16.clear data 0 audio_len;
                Frame.set_data frame field Content_pcm_s16.lift_data data
            | _ when Content_pcm_f32.is_format format ->
                let data =
                  Content_pcm_f32.get_data (Content.make ~length format)
                in
                Content_pcm_f32.clear data 0 audio_len;
                Frame.set_data frame field Content_pcm_f32.lift_data data
            | _ when Content.Video.is_format format ->
                let data =
                  self#generate_video ~field
                    ~create:(fun ~pos:_ ~width ~height () ->
                      let img = Video.Canvas.Image.create width height in
                      Video.Canvas.Image.iter Video.Image.blank img)
                    length
                in
                Frame.set_data frame field Content.Video.lift_data data
            | _
              when Content.Metadata.is_format format
                   || Content.Track_marks.is_format format ->
                frame
            | _ -> failwith "Invalid content type!")
        self#content_type
        (Frame.create ~length Frame.Fields.empty)

    method private blank_frame =
      match frame with
        | Some f -> f
        | None ->
            let f = self#make_frame in
            frame <- Some f;
            f

    (* Track length, one frame for an unsupported zero duration. *)
    method private track_length =
      let d = self#blank_duration in
      if d < 0. then None
      else (
        match Frame.main_of_seconds d with
          | 0 -> Some (Lazy.Mutexed.force Frame.size)
          | n -> Some n)

    val mutable track_ended = false

    (* The frame stops where the track ends, as the next track must be asked
       for in a segment of its own. *)
    method! private frame_end frame =
      if track_ended then `Track_end else super#frame_end frame

    method generate_frame =
      let track_length = self#track_length in
      let current = Atomic.get position in
      let continued =
        match (current, track_length) with
          | `Elapsed e, Some length when e < length -> Some e
          | `Elapsed e, None -> Some e
          | _ -> None
      in
      let elapsed = Option.value ~default:0 continued in
      let size = Lazy.Mutexed.force Frame.size in
      let length =
        match track_length with
          | None -> size
          | Some track_length -> Int.min size (track_length - elapsed)
      in
      track_ended <- track_length = Some (elapsed + length);
      (* A skip from another thread during this frame starts the next one. *)
      ignore
        (Atomic.compare_and_set position current (`Elapsed (elapsed + length)));
      let frame = Frame.slice self#blank_frame length in
      if continued = None then Frame.add_track_mark frame 0 else frame
  end

let blank =
  let return_t = Lang.internal_tracks_t () in
  Lang.add_operator "blank" ~category:(`Input `Passive)
    ~descr:"Produce silence and blank images." ~return_t
    [
      ( "duration",
        Lang.getter_t Lang.float_t,
        Some (Lang.float (-1.)),
        Some
          "Duration of blank tracks in seconds, Negative value means forever."
      );
    ]
    (fun p ->
      let d = Lang.to_float_getter (List.assoc "duration" p) in
      (new blank d :> source))
