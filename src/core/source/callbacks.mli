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

(** An ordered list of callbacks that a callback can be removed from.

    Callbacks a source holds live as long as it does, so anything registering on
    a source that outlives it has to be able to take its callbacks back.
    Callbacks only ever fire through {!run}, which computes their payload only
    when one of them is there to receive it. *)

type 'a t

val create : unit -> 'a t
val count : 'a t -> int

(** Register a callback and return the function releasing it. Calling that
    function more than once is a no-op. *)
val register : 'a t -> 'a -> unit -> unit

(** Register a callback that its registrant will never release. *)
val add : 'a t -> 'a -> unit

(** [run ?wants ?hold ~prepare callbacks apply] calls [apply callback payload]
    on every callback [wants] accepts, in registration order. [payload] is
    [prepare ()], computed once, and not at all when no callback is accepted.

    With [hold], the list is a snapshot taken by the first run after the
    previous one was released, and [hold] is given its release: a source passes
    its cycle's, so that registering and releasing during a streaming cycle
    apply from the next one. *)
val run :
  ?wants:('a -> bool) ->
  ?hold:((unit -> unit) -> unit) ->
  prepare:(unit -> 'payload) ->
  'a t ->
  ('a -> 'payload -> unit) ->
  unit
