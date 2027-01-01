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

let bits_per_second = Option.map (fun rate -> 1000 * rate)

let bitrate = function
  | Vorbis_format.VBR quality -> Vorbis.Quality quality
  | Vorbis_format.CBR rate ->
      let rate = bits_per_second (Some rate) in
      Vorbis.Managed { nominal = rate; minimum = rate; maximum = rate }
  | Vorbis_format.ABR (None, None, None) ->
      Vorbis.Managed
        { nominal = bits_per_second (Some 128); minimum = None; maximum = None }
  | Vorbis_format.ABR (minimum, nominal, maximum) ->
      Vorbis.Managed
        {
          nominal = bits_per_second nominal;
          minimum = bits_per_second minimum;
          maximum = bits_per_second maximum;
        }

let codec = function
  | Ogg_format.Vorbis { Vorbis_format.channels; mode; samplerate; fill } ->
      let samplerate = Deferred.force samplerate in
      {
        Ogg_encoder.encoder =
          Vorbis.encoder
            {
              Vorbis.channels;
              sample_rate = samplerate;
              bitrate = bitrate mode;
            };
        samplerate;
        bytes_per_page = fill;
      }
  | _ -> assert false

let () = Hashtbl.replace Ogg_encoder.codecs "vorbis" codec
