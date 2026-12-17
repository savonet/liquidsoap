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

(** Utility for operators that need to control child source clocks. See
    [clock.mli] for a more detailed description. *)

class virtual base ~check_self_sync children_val =
  object (self)
    initializer
      if check_self_sync then
        List.iter
          (fun c ->
            if (Lang.to_source c)#self_sync <> (`Static, None) then
              raise
                (Error.Invalid_value
                   ( c,
                     "This source may control its own latency and cannot be \
                      used with this operator.",
                     [] )))
          children_val

    method virtual id : string
    method virtual clock : Clock.t
    method virtual pos : Pos.Option.t
    method virtual on_before_streaming_cycle : (unit -> unit) -> unit
    method virtual on_wake_up : (unit -> unit) -> unit
    method virtual on_sleep : (unit -> unit) -> unit
    method virtual self_sync : [ `Dynamic | `Static ] * Clock.sync_source option
    method virtual cached_self_sync : Clock.self_sync
    method virtual source_type : Clock.source_type
    method virtual activations : Clock.activation list
    method virtual wake_up : Clock.source -> Clock.activation
    method child_clock_controller = None
    val mutable child_clock = None

    initializer
      let controller =
        Option.value self#child_clock_controller ~default:(`Clock self#clock)
      in
      child_clock <-
        Some
          (Clock.create ~controller ~sync:`Passive ~id:(Clock.id self#clock) ());

      self#on_before_streaming_cycle (fun () ->
          if not (Clock.started self#child_clock) then
            Clock.start self#child_clock;
          Clock.activate_pending_sources self#child_clock)

    method child_clock =
      match child_clock with Some c -> c | None -> assert false

    method virtual log : Log.t

    (* activation, source *)
    val mutable children =
      List.map (fun v -> (None, Lang.to_source v)) children_val

    initializer
      List.iter
        (fun (_, s) -> Clock.unify ~pos:self#pos self#child_clock s#clock)
        children;
      (* We need an early registration for sources such as source.dynamic. *)
      Clock.register_sub_clock self#clock self#child_clock;
      self#on_wake_up (fun () ->
          (* This is idenpotent so it's okay to do it twice the first time. *)
          Clock.register_sub_clock self#clock self#child_clock;
          children <-
            List.map
              (fun (a, s) ->
                assert (a = None);
                (Some (s#wake_up (self :> Clock.source)), s))
              children);
      self#on_sleep (fun () ->
          Clock.deregister_sub_clock self#clock self#child_clock;
          children <-
            List.map
              (fun (a, s) ->
                s#sleep (Option.get a);
                (None, s))
              children)

    method child_tick = Clock.tick self#child_clock

    method on_child_tick fn =
      Clock.on_tick self#child_clock fn;
      self#child_tick
  end
