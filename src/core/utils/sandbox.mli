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

val conf_rw : string list Dtools.Conf.t
val conf_ro : string list Dtools.Conf.t
val conf_network : bool Dtools.Conf.t

(** [command ~pos command] wraps [command] in the configured sandbox. A [`Shell]
    command line stays one, for running with [/bin/sh -c]; a [`Program] runs the
    sandbox binary with the program and its arguments appended to the sandbox's
    own, through no shell. When sandboxing is enabled but cannot be applied, it
    raises a runtime error of kind ["sandbox"] at [pos] rather than return
    [command] unsandboxed. *)
val command :
  pos:Pos.t list ->
  ?rw:string list ->
  ?ro:string list ->
  ?network:bool ->
  Process_handler.command ->
  Process_handler.command
