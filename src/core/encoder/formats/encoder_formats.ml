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

let string_of_stereo s = if s then "stereo" else "mono"

(** A property its writer adapts to the destination unless the script set it.
    Only [`Explicit] values are printed and checked against the destination. *)
type 'a adaptable = [ `Default | `Explicit of 'a ]

(* The id3v2 parameter of the MPEG audio formats, printed only when set. *)
let string_of_id3v2 : int option adaptable -> string = function
  | `Default -> ""
  | `Explicit None -> ",id3v2=false"
  | `Explicit (Some version) -> Printf.sprintf ",id3v2=%d" version

(* The bytes_per_page parameter of the Ogg codecs, printed only when set. *)
let string_of_bytes_per_page = function
  | None -> ""
  | Some size -> Printf.sprintf ",bytes_per_page=%d" size
