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

(** A value settled once per streaming cycle: computed on first read, then held
    until its owner releases it at the cycle's boundaries. *)

type 'a t

val make : unit -> 'a t
val find : 'a t -> 'a option
val release : 'a t -> unit

(** [get ~on_release settled compute] is the settled value, or [compute ()]
    settled and handed to [on_release] as the function releasing it. *)
val get : on_release:((unit -> unit) -> unit) -> 'a t -> (unit -> 'a) -> 'a
