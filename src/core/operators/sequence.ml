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

open Source

(** Given a list of [sources], play one track from each of the first sources,
    then loop on the last one. Optionally, merge tracks when advancing in the
    sequence. The [merge] flag will *not* merge tracks while looping on the last
    source -- this behavior would not be suited to the current use of [sequence]
    in transitions. *)
class sequence ?(name = "sequence") ?(merge = false)
  ?(new_track_on_source_switch = true) ?(single_track = true) sources =
  let self_sync_type = Source_sync.type_of_sources sources in
  let seq_sources = Atomic.make sources in
  object (self)
    inherit operator ~name sources
    inherit generate_from_multiple_sources ()

    (* Asked while the item that ends is still the head of the queue: a join
       is merged by what is being left, the last item's own tracks are not
       joins. *)
    method private next_entry =
      if merge && List.length (Atomic.get seq_sources) <> 1 then `Continue
      else if new_track_on_source_switch then `Track
      else `As_is

    method private self_sync =
      ( self_sync_type (),
        match Atomic.get seq_sources with
          | hd :: _ -> snd hd#cached_self_sync
          | [] -> None )

    (* The last item plays whenever an earlier one has nothing to deliver. *)
    method fallible =
      match List.rev sources with last :: _ -> last#fallible | [] -> true

    method queue = Atomic.get seq_sources

    (* The item says that it is finished: its track ended, or it will never
       deliver again. An item that only has nothing to deliver now is waited
       for, unless the last item can play: the sequence then moves on rather
       than deliver nothing. *)
    method private finished ~boundary ~last s =
      (boundary && single_track) || s#exhausted
      || ((not s#is_ready) && last#is_ready)

    (* The items that are finished, and what is left of the queue with the
       item to play at its head. [boundary] is about the head only. Changes
       nothing. *)
    method private next_item ~boundary =
      let rec skip ~boundary finished = function
        | s :: rest
          when rest <> []
               && self#finished ~boundary ~last:(List.hd (List.rev rest)) s ->
            skip ~boundary:false (s :: finished) rest
        | queue -> (List.rev finished, queue)
      in
      skip ~boundary [] self#queue

    (* What a probe decided: acted on when the frame is read. *)
    val mutable decided = ([], [])

    method private choose_next_source ~boundary =
      decided <- self#next_item ~boundary;
      match snd decided with s :: _ -> s#is_ready | [] -> false

    method private enter_chosen_source =
      let finished, queue = decided in
      if finished <> [] then (
        self#leave_source;
        Atomic.set seq_sources queue;
        List.iter
          (fun s ->
            self#log#info "Finished with %s" s#id;
            self#release_source s)
          finished);
      decided <- ([], queue);
      match queue with s :: _ -> Some s | [] -> None

    method private compute_remaining =
      if merge then (
        let ( + ) a b = if a < 0 || b < 0 then -1 else a + b in
        List.fold_left ( + ) 0 (List.map (fun s -> s#remaining) self#queue))
      else (List.hd self#queue)#remaining

    method effective_source =
      match self#queue with
        | s :: _ -> s#effective_source
        | _ -> (self :> Source.source)

    (* The track of the item being read is over. A merged sequence is one
       track: aborting it also drops every item up to the last one, which is
       then entered at its start. *)
    method abort_track =
      self#end_track;
      (match self#queue with
        | [] -> ()
        | current :: rest ->
            current#abort_track;
            if merge && rest <> [] then (
              let last = List.hd (List.rev rest) in
              let dropped = List.filter (fun s -> s != last) self#queue in
              self#leave_source;
              Atomic.set seq_sources [last];
              List.iter self#release_source dropped));
      (* What a probe decided before the abort no longer applies. *)
      decided <- ([], self#queue)
  end

class merge_tracks source =
  object
    inherit operator ~name:"sequence" [source]
    method fallible = source#fallible
    method private can_generate_frame = source#is_ready
    method abort_track = source#abort_track
    method private compute_remaining = -1
    method private self_sync = source#cached_self_sync
    method effective_source = source#effective_source

    method private generate_frame =
      let buf = source#get_frame in
      Frame.set buf Frame.Fields.track_marks
        (Content.make ~length:(Frame.position buf)
           Content_timed.Track_marks.format)
  end

let _ =
  let frame_t = Lang.frame_t (Lang.univ_t ()) Frame.Fields.empty in
  Lang.add_operator "sequence"
    [
      ( "merge",
        Lang.bool_t,
        Some (Lang.bool false),
        Some
          "Merge tracks when advancing from one source to the next one. This \
           will NOT merge consecutive tracks from the last source; see \
           merge_tracks() if you need that too." );
      ( "single_track",
        Lang.bool_t,
        Some (Lang.bool true),
        Some
          "Advance to the new track in the sequence on new track. Set to \
           `false` to play each source until it becomes unavailable." );
      ("", Lang.list_t (Lang.source_t frame_t), None, None);
    ]
    ~category:`Track
    ~descr:
      "Play a sequence of sources. By default, play one track per source, \
       except for the last one which is played as much as available."
    ~return_t:frame_t
    ~meth:
      [
        {
          name = "queue";
          scheme = ([], Lang.fun_t [] (Lang.list_t (Lang.source_t frame_t)));
          descr = "Return the current sequence of source";
          value =
            (fun s ->
              Lang.val_fun [] (fun _ ->
                  Lang.list (List.map Lang.source s#queue)));
        };
      ]
    (fun p ->
      new sequence
        ~merge:(Lang.to_bool (List.assoc "merge" p))
        ~single_track:(Lang.to_bool (List.assoc "single_track" p))
        (Lang.to_source_list (List.assoc "" p)))
