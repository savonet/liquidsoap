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

let make_audio name params =
  match name with
    | "vorbis" -> Some (Lang_vorbis.make params)
    | "vorbis.cbr" -> Some (Lang_vorbis.make_cbr params)
    | "vorbis.abr" -> Some (Lang_vorbis.make_abr params)
    | "opus" -> Some (Lang_opus.make params)
    | "speex" -> Some (Lang_speex.make params)
    | "flac" -> Some (Lang_flac.make_ogg params)
    | _ -> None

let raise_error = Format_builders.raise_error ~pos:None

let add_stream ogg = function
  | `Encoder ("theora", params) ->
      if ogg.Ogg_format.video <> None then
        raise_error "%ogg takes a single video stream";
      { ogg with Ogg_format.video = Some (Lang_theora.make params) }
  | `Encoder (name, params) -> (
      match make_audio name params with
        | None -> raise_error (Printf.sprintf "%%ogg cannot hold %%%s" name)
        | Some _ when ogg.Ogg_format.audio <> None ->
            raise_error "%ogg takes a single audio stream"
        | audio -> { ogg with Ogg_format.audio })
  | param -> Format_builders.raise_generic_error param

let make params =
  Format_value.Ogg
    (List.fold_left add_stream { Ogg_format.audio = None; video = None } params)

let () = Format_builders.register "ogg" make
