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

(** Custom classes for easy creation of output nodes. *)

val fallibility_check : bool ref

(** Parameters needed to instantiate an output. *)
val proto : (string * Lang.t * Lang.value option * string option) list

class virtual output :
  output_kind:string ->
  ?clock:Clock.t ->
  ?name:string ->
  infallible:bool ->
  register_telnet:bool ->
  Lang.value ->
  bool ->
object
  inherit Source.active_source
  method fallible : bool
  method private compute_remaining : int
  method abort_track : unit
  method private can_generate_frame : bool
  method private generate_frame : Frame.t
  method state : Start_stop.state
  method transition_to : Start_stop.state -> unit
  method execute_transition : Start_stop.state -> unit
  method effective_source : Source.source
  method output : unit
  method on_start : (unit -> unit) -> unit
  method register_on_output : (before:bool -> unit -> unit) -> unit -> unit
  method on_output : (before:bool -> unit -> unit) -> unit
  method register_on_start : (unit -> unit) -> unit -> unit
  method on_stop : (unit -> unit) -> unit
  method register_on_stop : (unit -> unit) -> unit -> unit
  method private video_dimensions : int * int
  method private reset : unit
  method private on_unavailable_source : [ `Stop | `Hold ]
  method virtual private send_frame : Frame.t -> unit
  method virtual private start : unit
  method virtual private stop : unit
end

class virtual ['a] encoded :
  output_kind:string ->
  ?clock:Clock.t ->
  name:string ->
  infallible:bool ->
  register_telnet:bool ->
  autostart:bool ->
  export_cover_metadata:bool ->
  Lang.value ->
object
  inherit output
  method private send_frame : Frame.t -> unit
  method virtual private encode : Frame.t -> 'a

  (** The metadata in effect at the position the output has reached. *)
  method private current_metadata : Frame.Metadata.t

  (** The output's own reaction to a piece's metadata, given in full, before its
      exported form is offered to the writer. *)
  method private on_metadata : Frame.Metadata.t -> unit

  (** Its exported form: what a writer built now starts with. *)
  method private initial_metadata : Frame.Metadata.Export.t

  method virtual private encode_metadata : Frame.Metadata.Export.t -> unit
  method virtual private send : 'a -> unit
  method private reset : unit
  method virtual private start : unit
  method virtual private stop : unit
  method private set_encoding_order : [ `Data_first | `Metadata_first ] -> unit
end

class dummy :
  ?clock:Clock.t ->
  infallible:bool ->
  autostart:bool ->
  register_telnet:bool ->
  Lang.value ->
object
  inherit output
  method private reset : unit
  method private start : unit
  method private stop : unit
  method private send_frame : Frame.t -> unit
  method private self_sync : Source.self_sync
end
