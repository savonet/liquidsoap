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

(** Fixed-point MP3 encoder *)

open Shine_format

let create_encoder ~samplerate ~bitrate ~quality ~channels =
  Shine.create { Shine.channels; samplerate; bitrate; quality }

(* Asked whenever the format is built or given to an output: the library's
   range is known only here. *)
let check_quality = function
  | Some quality when quality > Shine.max_quality ->
      Lang_encoder.raise_error ~pos:None
        (Printf.sprintf "invalid quality %d: libshine offers 0 to %d" quality
           Shine.max_quality)
  | _ -> ()

(* Samples of delay of an mp3 decoder's synthesis filter. *)
let mp3_decoder_delay = 529

(* The encoder-information frame of the file form. shine 4.0 renders its own:
   it alone knows the frame count once frames wait in its bit reservoir. *)
type info_frame = [ `Library of string | `Own of int * Mpeg_info_frame.t ]

let writer shine ({ Encoder.sink; initial_metadata; _ } as creation) =
  let channels = shine.channels in
  let samplerate = Deferred.force shine.samplerate in
  let tag = Encoder.id3v2_tag creation shine.id3v2 initial_metadata in
  let enc =
    create_encoder ~samplerate ~bitrate:shine.bitrate ~quality:shine.quality
      ~channels
  in
  let delay = Shine.encoder_delay enc in
  let info_frame =
    match (Encoder.file_seek creation, Shine.info_frame ~samples:0 enc) with
      | Some seek, Some placeholder -> Some (seek, `Library placeholder)
      | Some seek, None ->
          Some
            ( seek,
              `Own
                ( delay,
                  Mpeg_info_frame.create ~samplerate ~channels
                    ~bitrate:shine.bitrate ) )
      | None, _ -> None
  in
  let frames = ref 0 in
  let audio_bytes = ref 0 in
  let audio_crc = ref 0 in
  let input_samples = ref 0 in
  let samplerate_converter = Audio_converter.Samplerate.create channels in
  let src_freq = float (Frame.audio_of_seconds 1.) in
  let dst_freq = float samplerate in
  (* Shine accepts data of a fixed length.. *)
  let samples = Frame.main_of_audio (Shine.samples_per_pass enc) in
  let buf =
    Generator.create
      (Frame.Fields.make ~audio:(Content.Audio.format_of_channels channels) ())
  in
  let encoded = Strings.Mutable.empty () in
  Strings.Mutable.add encoded tag;
  Option.iter
    (fun (_, info_frame) ->
      Strings.Mutable.add encoded
        (match info_frame with
          | `Library placeholder -> placeholder
          | `Own (delay, info_frame) ->
              Mpeg_info_frame.render info_frame ~frames:0 ~bytes:0 ~music_crc:0
                ~delay ~padding:0))
    info_frame;
  let add_audio bytes =
    audio_bytes := !audio_bytes + String.length bytes;
    (match info_frame with
      | Some (_, `Own _) ->
          audio_crc := Mpeg_info_frame.crc16_update !audio_crc bytes
      | _ -> ());
    Strings.Mutable.add encoded bytes
  in
  (* A pass is one frame with shine 3.x, the only case its count is used. *)
  let encode_pass pcm =
    incr frames;
    add_audio (Shine.encode_buffer enc pcm)
  in
  (* Encodes samples at the stream's rate: those of a frame, and at the end
     those the rate converter still holds. *)
  let encode_converted b start len =
    input_samples := !input_samples + len;
    let start = Frame.main_of_audio start in
    let len = Frame.main_of_audio len in
    Generator.put buf Frame.Fields.audio
      (Content.sub (Content.Audio.lift_data b) start len);
    while Generator.length buf > samples do
      let pcm =
        Content.Audio.get_data
          (Frame.Fields.find Frame.Fields.audio (Generator.slice buf samples))
      in
      encode_pass pcm
    done;
    Strings.Mutable.flush encoded
  in
  let encode frame =
    let b = AFrame.pcm frame in
    let len = AFrame.position frame in
    let b, start, len =
      Audio_converter.Samplerate.resample samplerate_converter
        (dst_freq /. src_freq) b 0 len
    in
    encode_converted b start len
  in
  let encode_drained () =
    let tail = Audio_converter.Samplerate.drain samplerate_converter in
    encode_converted tail 0 (Mm.Audio.length tail)
  in
  let stop () =
    let tail = encode_drained () in
    let pass = Shine.samples_per_pass enc in
    let remaining = Generator.length buf in
    if remaining > 0 then begin
      let pcm =
        Content.Audio.get_data
          (Frame.Fields.find Frame.Fields.audio (Generator.slice buf remaining))
      in
      let padded =
        Array.map
          (fun channel ->
            let padded = Array.make pass 0. in
            Array.blit channel 0 padded 0 (min pass (Array.length channel));
            padded)
          pcm
      in
      encode_pass padded
    end;
    (* Workaround for shine 3.x, whose flush leaves its last [delay] samples
       in the encoder while decoders output [mp3_decoder_delay] samples late:
       silent passes push both out, adding up to a frame of silence. *)
    if not Shine.flush_drains then
      for _ = 1 to (delay + mp3_decoder_delay + pass - 1) / pass do
        encode_pass (Array.init channels (fun _ -> Array.make pass 0.))
      done;
    add_audio (Shine.flush enc);
    Strings.append tail (Strings.Mutable.flush encoded)
  in
  (* The placeholder follows the tag: the final frame goes over it. *)
  let write_info_frame () =
    Option.iter
      (fun (seek, info_frame) ->
        let final =
          match info_frame with
            | `Library _ ->
                Option.get (Shine.info_frame ~samples:!input_samples enc)
            | `Own (delay, info_frame) ->
                let padding =
                  (!frames * Mpeg_info_frame.samples_per_frame info_frame)
                  - delay - !input_samples
                in
                Mpeg_info_frame.render info_frame ~frames:!frames
                  ~bytes:!audio_bytes ~music_crc:!audio_crc ~delay ~padding
        in
        seek (String.length tag);
        sink.Encoder.write (Strings.of_string final))
      info_frame
  in
  Encoder.writer_of_encoder ~before_end:write_info_frame
    {
      Encoder.encode_metadata = (fun _ -> ());
      header = (fun () -> Strings.empty);
      encode;
      stop;
      bitrate = (fun () -> None);
      access_points = None;
      restart_offset = (fun () -> None);
    }
    sink

let () =
  Plug.register Encoder.plug "shine" ~doc:"SHINE fixed-point mp3 encoder."
    (function
    | Encoder.Shine m ->
        check_quality m.quality;
        Some (writer m)
    | _ -> None)
