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

(** An Ogg format holds one audio stream. None is the bare [%ogg], which typing
    refuses. *)
type audio =
  | Vorbis of Vorbis_format.t
  | Flac of Flac_format.t
  | Opus of Opus_format.t

type t = { audio : audio option }

let string_of_audio = function
  | Vorbis v -> Vorbis_format.to_string v
  | Flac v -> Flac_format.to_string v
  | Opus o -> Opus_format.to_string o

let channels = function
  | Vorbis { Vorbis_format.channels; _ }
  | Flac { Flac_format.channels; _ }
  | Opus { Opus_format.channels; _ } ->
      channels

let to_string { audio } =
  Printf.sprintf "%%ogg(%s)" (Option.fold ~none:"" ~some:string_of_audio audio)
