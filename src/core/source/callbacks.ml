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

module Queue = Queues.Queue

type 'a t = {
  ids : int Atomic.t;
  entries : (int * 'a) Queue.t;
  held : 'a list Per_cycle.t;
}

let create () =
  { ids = Atomic.make 0; entries = Queue.create (); held = Per_cycle.make () }

let count { entries } = Queue.length entries
let snapshot { entries } = List.map snd (Queue.elements entries)

let register t fn =
  let id = Atomic.fetch_and_add t.ids 1 in
  Queue.push t.entries (id, fn);
  fun () -> Queue.filter_out t.entries (fun (id', _) -> id' = id)

let add t fn =
  let _release = register t fn in
  ()

let run ?(wants = fun _ -> true) ?hold ~prepare t apply =
  let callbacks =
    match hold with
      | Some on_release ->
          Per_cycle.get ~on_release t.held (fun () -> snapshot t)
      | None -> snapshot t
  in
  match List.filter wants callbacks with
    | [] -> ()
    | callbacks ->
        let payload = prepare callbacks in
        List.iter (fun fn -> apply fn payload) callbacks
