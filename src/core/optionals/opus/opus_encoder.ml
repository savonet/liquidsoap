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

let frame_duration = function
  | 2.5 -> `Ms_2_5
  | 5. -> `Ms_5
  | 10. -> `Ms_10
  | 20. -> `Ms_20
  | 40. -> `Ms_40
  | 60. -> `Ms_60
  | duration ->
      raise
        (Ogg.Invalid_configuration
           (Printf.sprintf "frame_size is %g ms" duration))

let config
    {
      Opus_format.application;
      bitrate;
      complexity;
      channels;
      frame_size;
      max_bandwidth;
      mode;
      samplerate;
      signal;
      fill = _;
      dtx;
      phase_inversion;
    } =
  {
    Opus.channels;
    sample_rate = samplerate;
    application = Option.value ~default:`Audio application;
    bitrate =
      (match bitrate with
        | `Auto -> `Auto
        | `Bitrate_max -> `Max
        | `Bitrate bitrate -> `Bits_per_second bitrate);
    vbr =
      (match mode with
        | Opus_format.CBR -> `None
        | Opus_format.VBR true -> `Constrained
        | Opus_format.VBR false -> `Unconstrained);
    frame_duration = frame_duration frame_size;
    complexity;
    max_bandwidth =
      Option.map
        (function
          | `Narrow_band -> `Narrow
          | `Medium_band -> `Medium
          | `Wide_band -> `Wide
          | `Super_wide_band -> `Super_wide
          | `Full_band -> `Full)
        max_bandwidth;
    signal =
      (match signal with
        | None | Some `Auto -> None
        | Some ((`Voice | `Music) as signal) -> Some signal);
    dtx;
    phase_inversion;
  }

let codec = function
  | Ogg_format.Opus opus ->
      {
        Ogg_encoder.encoder = Opus.encoder (config opus);
        samplerate = opus.Opus_format.samplerate;
        bytes_per_page = opus.Opus_format.fill;
      }
  | _ -> assert false

let () = Hashtbl.replace Ogg_encoder.codecs "opus" codec
