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

let codec = function
  | Ogg_format.Flac
      { Flac_format.channels; bits_per_sample; samplerate; compression; fill }
    ->
      let samplerate = Deferred.force samplerate in
      {
        Ogg_encoder.encoder =
          Flac_ogg.encoder
            {
              Flac.channels;
              sample_rate = samplerate;
              bits_per_sample;
              compression;
            };
        samplerate;
        bytes_per_page = fill;
      }
  | _ -> assert false

let () = Hashtbl.replace Ogg_encoder.codecs "flac" codec
