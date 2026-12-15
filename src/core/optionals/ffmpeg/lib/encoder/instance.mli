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

(** One [%ffmpeg] encoder instance (encoder.md): the container, its streams in
    track order, options, encoding, metadata, stop and container restarts. It is
    registered as the encoder plug-in of [%ffmpeg] formats when the layer is
    linked. The factory's [interrupt] covers every blocking I/O of a [`Url]
    target (encoder.md §1). *)

(** With [direct], the muxer writes and seeks in that sink itself, and the
    encoder returns no bytes. *)
val create :
  ?interrupt:(unit -> bool) ->
  ?direct:Encoder.sink ->
  ?filename:string ->
  ?tls_hint:Opts.tls_hint ->
  pos:Pos.t option ->
  name:string ->
  Frame.Metadata.Export.t ->
  Liquidsoap_ffmpeg_formats.Encoder_format.t ->
  Encoder.encoder

(** The format for a destination: the options it decides (encoder.md §3.5), for
    a writer that does not go through the plug-in. [file] is a file written from
    its first byte. *)
val for_destination :
  capabilities:Encoder.capabilities ->
  file:bool ->
  Liquidsoap_ffmpeg_formats.Encoder_format.t ->
  Liquidsoap_ffmpeg_formats.Encoder_format.t
