type place = { start : int; serials : int list }
type event = Gap of int option | Audio of float array array

type t = {
  place : place;
  serial : int;
  codec : string;
  others : string list;
  audio : int option;
  format : Decoder.format;
  instance : Decoder.instance;
  mutable packets : Depacketizer.t;
  mutable timeline : Timeline.t;
  mutable from : int;
  mutable pending : string list;
  mutable granule : int option;
  mutable eos : bool;
  mutable previous : string option;
  mutable damage : int option;
  mutable heard : bool;
}

let timeline { Decoder.pre_skip; drop_early; _ } =
  Timeline.create ~pre_skip ~drop_early

let create ~place ~serial ~codec ~others ~packets ~audio ~instance format =
  {
    place;
    serial;
    codec;
    others;
    audio;
    format;
    instance;
    packets;
    timeline = timeline format;
    from = min_int;
    pending = [];
    granule = None;
    eos = false;
    previous = None;
    damage = None;
    heard = false;
  }

let close t = t.instance.close ()

let rewind t =
  t.instance.restart ();
  t.packets <- Depacketizer.create ();
  t.timeline <- timeline t.format;
  t.from <- min_int;
  t.pending <- [];
  t.granule <- None;
  t.eos <- false;
  t.previous <- None;
  t.damage <- None;
  t.heard <- false

let join t ~origin =
  rewind t;
  Timeline.join t.timeline ~origin

let drop_before t from = t.from <- from

let damaged t =
  if t.damage = None then t.damage <- Some t.timeline.next;
  Timeline.lose t.timeline;
  t.instance.restart ();
  t.previous <- None

(* Total duration of packets that follow each other, and whether some have none. *)
let measure t ~previous packets =
  let total, malformed, _ =
    List.fold_left
      (fun (total, malformed, previous) packet ->
        match t.instance.duration ~previous packet with
          | Some duration -> (total + duration, malformed, Some packet)
          | None -> (total, true, None))
      (0, false, previous) packets
  in
  (total, malformed)

let start_page t =
  let total, malformed = measure t ~previous:t.previous t.pending in
  let { Timeline.clock; next; _ } = t.timeline in
  Timeline.start_page t.timeline ~total ~malformed ~eos:t.eos t.granule;
  if clock = `Floating then
    t.damage <- Option.map (( + ) (t.timeline.next - next)) t.damage

let load t packets ~granule ~eos =
  t.pending <- packets;
  t.eos <- eos;
  t.granule <- granule;
  if packets <> [] then (
    start_page t;
    t.heard <- true)

let add_page t (page : Page.t) =
  let packets, hole = Depacketizer.add t.packets page in
  if hole && t.heard then damaged t;
  load t packets ~granule:(Page.known_granule page) ~eos:page.eos

let has_packets t = t.pending <> []
let ended t = t.eos && t.pending = []
let first_sample t = max t.timeline.origin t.from

(* [None] when what was lost would have been dropped. *)
let gap t ~until =
  Option.bind t.damage (fun damage ->
      t.damage <- None;
      if until < first_sample t then None
      else (
        let lost = until - max damage (first_sample t) in
        Some (Gap (if lost > 0 then Some lost else None))))

let position t = max 0 (max t.timeline.next t.from - t.timeline.origin)

let slice samples first length =
  if first = 0 && length = Array.length samples.(0) then samples
  else Array.map (fun channel -> Array.sub channel first length) samples

let emit t samples =
  let start = t.timeline.next in
  let stop = start + Array.length samples.(0) in
  let stop =
    match t.granule with
      | Some granule when t.eos -> max start (min stop granule)
      | _ -> stop
  in
  t.timeline.next <- stop;
  let first = max start (first_sample t) in
  if first >= stop then []
  else (
    let gap = gap t ~until:start in
    let at = first - t.timeline.origin in
    let audio = Audio (slice samples (first - start) (stop - first)) in
    List.map (fun event -> (event, at)) (Option.to_list gap @ [audio]))

(* A packet gives the position after it by its duration, or else by the packets that
   follow on its page. *)
let refuse t duration rest =
  let clock = t.timeline.clock in
  damaged t;
  let total, malformed = measure t ~previous:None rest in
  match (duration, t.granule, rest) with
    | Some duration, _, _ ->
        t.timeline.next <- t.timeline.next + duration;
        t.timeline.clock <- clock
    | None, Some granule, _ :: _ when not (t.eos || malformed) ->
        t.timeline.next <- granule - total;
        t.timeline.clock <- `Sure
    | None, _, _ -> ()

let step t =
  match t.pending with
    | [] -> []
    | packet :: rest ->
        t.pending <- rest;
        let duration = t.instance.duration ~previous:t.previous packet in
        let samples =
          Option.bind duration (fun _ -> t.instance.decode packet)
        in
        let events =
          match samples with
            | Some samples ->
                t.previous <- Some packet;
                emit t samples
            | None ->
                refuse t duration rest;
                []
        in
        if rest = [] then Timeline.end_page t.timeline ~eos:t.eos t.granule;
        events

let skim t =
  let total, _ = measure t ~previous:t.previous t.pending in
  t.timeline.next <- t.timeline.next + total;
  if t.pending <> [] then
    t.previous <- Some (List.nth t.pending (List.length t.pending - 1));
  t.pending <- []

let finish t ~torn =
  if torn && not t.eos then damaged t;
  Option.map
    (fun gap -> (gap, position t))
    (gap t ~until:(max t.timeline.next (first_sample t)))
