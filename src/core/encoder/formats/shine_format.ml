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

type t = {
  channels : int;
  samplerate : Deferred.t;
  bitrate : int;
  quality : int option;
  id3v2 : int option Encoder_formats.adaptable;
}

let to_string m =
  Printf.sprintf "%%shine(channels=%d,samplerate=%d,bitrate=%d%s%s)" m.channels
    (Deferred.peek m.samplerate)
    m.bitrate
    (match m.quality with
      | Some quality -> Printf.sprintf ",quality=%d" quality
      | None -> "")
    (Encoder_formats.string_of_id3v2 m.id3v2)

let bitrate m = m.bitrate * 1000
