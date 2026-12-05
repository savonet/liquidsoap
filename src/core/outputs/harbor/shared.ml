(* What admissions and delivery passes read without a lock: where listeners
   can start, and markers, newest first. The streaming clock publishes a new
   snapshot before appending the bytes it points to. *)
type snapshot = { records : Shared_stream.t; markers : (int * Icy.event) list }

(* [lock] serialises the encoder's use with its stop, and the store's
   writes. A listener joining while [held] gets no burst. *)
type t = {
  factory : string -> Frame.Metadata.Export.t -> Encoder.encoder;
  buffer : int;
  burst : int option;
  held : bool Atomic.t;
  metaint : int;
  store : Store.t;
  snapshot : snapshot Atomic.t;
  lock : Mutex.t;
  mutable encoder : Encoder.encoder option;
}

type encoded = { data : Strings.t; chunk : Shared_stream.chunk option }

let create ~factory ~buffer ~burst ~metaint () =
  {
    factory;
    buffer;
    burst;
    held = Atomic.make false;
    metaint;
    store = Store.create ~retain:buffer ();
    snapshot = Atomic.make { records = Shared_stream.empty; markers = [] };
    lock = Mutex.create ();
    encoder = None;
  }

let newest_start snapshot ~tail =
  Option.value ~default:tail (Shared_stream.newest snapshot.records)

let rec marker_at markers offset =
  match markers with
    | [] -> None
    | (position, event) :: _ when position <= offset -> Some event
    | _ :: rest -> marker_at rest offset

(* Keeps the entries inside the window [N - buffer, T), and the marker in
   effect at its start. *)
let prune t snapshot =
  let window = newest_start snapshot ~tail:max_int - t.buffer in
  let records = Shared_stream.prune snapshot.records ~window in
  let rec markers = function
    | [] -> []
    | ((position, _) as marker) :: rest ->
        if position <= window then [marker] else marker :: markers rest
  in
  { records; markers = markers snapshot.markers }

let append t { data; chunk } =
  let tail = Store.tail t.store in
  let snapshot = Atomic.get t.snapshot in
  let snapshot =
    match chunk with
      | Some chunk ->
          {
            snapshot with
            records = Shared_stream.append snapshot.records ~tail chunk;
          }
      | None -> snapshot
  in
  Atomic.set t.snapshot (prune t snapshot);
  Strings.iter
    (fun bytes offset length ->
      Store.append t.store (Bytes.unsafe_of_string bytes) offset length)
    data

let encoded encoder data =
  { data; chunk = Some (Shared_stream.chunk encoder data) }

let start t ~name ~last =
  Mutex.protect t.lock (fun () ->
      let initial =
        match last with
          | Some (metadata, _) -> metadata
          | None -> Frame.Metadata.Export.empty
      in
      t.encoder <- Some (t.factory name initial);
      let tail = Store.tail t.store in
      Atomic.set t.snapshot
        {
          records = Shared_stream.empty;
          markers =
            (match last with Some (_, event) -> [(tail, event)] | None -> []);
        })

let running t = Mutex.protect t.lock (fun () -> t.encoder <> None)

let stop t =
  Mutex.protect t.lock (fun () ->
      match t.encoder with
        | None -> ()
        | Some encoder ->
            t.encoder <- None;
            let data = encoder.Encoder.stop () in
            append t (encoded encoder data))

let hold t = Atomic.set t.held true

let encode t frame =
  Atomic.set t.held false;
  Mutex.protect t.lock (fun () ->
      match t.encoder with
        | None -> { data = Strings.empty; chunk = None }
        | Some encoder -> encoded encoder (encoder.Encoder.encode frame))

let send t encoded = Mutex.protect t.lock (fun () -> append t encoded)

let metadata t metadata event =
  Mutex.protect t.lock (fun () ->
      let snapshot = Atomic.get t.snapshot in
      Atomic.set t.snapshot
        {
          snapshot with
          markers = (Store.tail t.store, event) :: snapshot.markers;
        };
      match t.encoder with
        | Some encoder -> encoder.Encoder.encode_metadata metadata
        | None -> ())

(* With no history, a listener waits for the first candidate written from the
   tail on: the tail is not in general a place where a decoder can start. The
   store keeps only the [buffer] bytes before the tail readable. *)
let start_point t snapshot ~tail ~burst =
  match burst with
    | Some history when history > 0 && not (Atomic.get t.held) -> (
        let window = tail - t.buffer in
        match Shared_stream.choose snapshot.records ~tail ~window ~history with
          | Some candidate -> `Joined candidate
          | None -> `Waiting tail)
    | _ -> `Waiting tail

type preroll = { data : string; mutable sent : int }

(* A listener owes its preroll, waits for a candidate written from [from], or
   has joined the stream and reads it from [offset]. *)
type progress =
  | Prerolling of preroll
  | Waiting of { from : int }
  | Joined of { mutable offset : int }

(* [carried] holds the unsent initial bytes, or the rest of a block of which
   only part was accepted; it goes out before any further stream byte. *)
type listener = {
  base : Listener.t;
  icy : bool;
  mutable progress : progress;
  mutable carried : string;
  mutable carried_offset : int;
  mutable position : Icy.position;
}

type segment =
  | Carried of int
  | Block of string * Icy.position
  | Stream of int
  | Preroll of int

let pending t listener =
  listener.carried_offset < String.length listener.carried
  ||
    match listener.progress with
    | Prerolling _ -> true
    | Waiting { from } ->
        Shared_stream.first_from (Atomic.get t.snapshot).records from <> None
    | Joined joined -> joined.offset < Store.tail t.store

let commit listener segments accepted =
  let rec go accepted = function
    | [] -> ()
    | _ when accepted = 0 -> ()
    | Carried length :: rest ->
        let sent = min accepted length in
        listener.carried_offset <- listener.carried_offset + sent;
        if listener.carried_offset >= String.length listener.carried then (
          listener.carried <- "";
          listener.carried_offset <- 0);
        go (accepted - sent) rest
    | Block (block, position) :: rest ->
        let length = String.length block in
        listener.position <- position;
        if accepted >= length then go (accepted - length) rest
        else (
          listener.carried <- String.sub block accepted (length - accepted);
          listener.carried_offset <- 0)
    | Stream length :: rest ->
        let sent = min accepted length in
        (match listener.progress with
          | Joined joined -> joined.offset <- joined.offset + sent
          | Prerolling _ | Waiting _ -> ());
        listener.position <- Icy.advance listener.position sent;
        go (accepted - sent) rest
    | Preroll length :: rest ->
        let sent = min accepted length in
        (match listener.progress with
          | Prerolling preroll -> preroll.sent <- preroll.sent + sent
          | Waiting _ | Joined _ -> ());
        listener.position <- Icy.advance listener.position sent;
        go (accepted - sent) rest
  in
  go accepted segments

(* The bytes a listener starting at [candidate] is sent first, from ICY
   position [position]. *)
let entry t snapshot ~icy ~position { Shared_stream.offset; header } =
  let header = Strings.to_string header in
  if icy then
    Icy.interleave ~metaint:t.metaint position
      (marker_at snapshot.markers offset)
      header
  else (header, position)

(* Joins once the listener's carried bytes are sent. *)
let join_at t listener snapshot candidate =
  let header, position =
    entry t snapshot ~icy:listener.icy ~position:listener.position candidate
  in
  listener.progress <- Joined { offset = candidate.Shared_stream.offset };
  listener.carried <- header;
  listener.carried_offset <- 0;
  listener.position <- position

(* The burst of a listener whose preroll is sent is shortened by the preroll,
   as Icecast does with intros. *)
let finish_preroll t listener preroll =
  let snapshot = Atomic.get t.snapshot in
  let burst =
    Option.map (fun burst -> max 0 (burst - String.length preroll.data)) t.burst
  in
  match start_point t snapshot ~tail:(Store.tail t.store) ~burst with
    | `Joined candidate -> join_at t listener snapshot candidate
    | `Waiting from -> listener.progress <- Waiting { from }

(* Offers the carried bytes then the preroll, with empty ICY blocks where the
   position requires them, and joins the stream once all of it is accepted. *)
let flush_preroll t listener preroll ~scratch =
  let capacity = Bytes.length scratch in
  let carried = String.length listener.carried - listener.carried_offset in
  let first = min carried capacity in
  Bytes.blit_string listener.carried listener.carried_offset scratch 0 first;
  let total = String.length preroll.data in
  let rec stage ~fill ~sent ~position segments =
    if fill >= capacity || sent >= total then (fill, segments)
    else if listener.icy && Icy.room ~metaint:t.metaint position = 0 then (
      let block, after = Icy.next_block position None in
      let length = String.length block in
      if fill + length >= capacity then (fill, segments)
      else (
        Bytes.blit_string block 0 scratch fill length;
        stage ~fill:(fill + length) ~sent ~position:after
          (Block (block, after) :: segments)))
    else (
      let length = min (capacity - fill) (total - sent) in
      let length =
        if listener.icy then min length (Icy.room ~metaint:t.metaint position)
        else length
      in
      Bytes.blit_string preroll.data sent scratch fill length;
      stage ~fill:(fill + length) ~sent:(sent + length)
        ~position:(Icy.advance position length)
        (Preroll length :: segments))
  in
  let fill, segments =
    if first < carried then (first, [])
    else stage ~fill:first ~sent:preroll.sent ~position:listener.position []
  in
  let segments =
    (if first > 0 then [Carried first] else []) @ List.rev segments
  in
  let accepted =
    if fill = 0 then 0 else Listener.write listener.base scratch 0 fill
  in
  if accepted = -1 then Listener.mark_closed listener.base
  else (
    commit listener segments accepted;
    if
      preroll.sent >= total
      && listener.carried_offset >= String.length listener.carried
    then finish_preroll t listener preroll)

let flush_stream t listener ~offset ~scratch =
  let tail = Store.tail t.store in
  let snapshot = Atomic.get t.snapshot in
  if offset < newest_start snapshot ~tail - t.buffer then
    Listener.close_for_overflow listener.base
  else (
    let capacity = Bytes.length scratch in
    let carried = String.length listener.carried - listener.carried_offset in
    let first = min carried capacity in
    Bytes.blit_string listener.carried listener.carried_offset scratch 0 first;
    let rec stage ~fill ~offset ~position ~valid segments =
      if fill >= capacity || offset >= tail then (fill, valid, segments)
      else if listener.icy && Icy.room ~metaint:t.metaint position = 0 then (
        let block, after =
          Icy.next_block position (marker_at snapshot.markers offset)
        in
        let length = String.length block in
        if fill + length >= capacity then (fill, valid, segments)
        else (
          Bytes.blit_string block 0 scratch fill length;
          stage ~fill:(fill + length) ~offset ~position:after ~valid
            (Block (block, after) :: segments)))
      else (
        let length = min (capacity - fill) (tail - offset) in
        let length =
          if listener.icy then min length (Icy.room ~metaint:t.metaint position)
          else length
        in
        let valid = Store.read t.store ~offset ~length scratch fill && valid in
        stage ~fill:(fill + length) ~offset:(offset + length)
          ~position:(Icy.advance position length)
          ~valid
          (Stream length :: segments))
    in
    let fill, valid, segments =
      if first < carried then (first, true, [])
      else stage ~fill:first ~offset ~position:listener.position ~valid:true []
    in
    let segments =
      (if first > 0 then [Carried first] else []) @ List.rev segments
    in
    if not valid then Listener.close_for_overflow listener.base
    else if fill > 0 then (
      match Listener.write listener.base scratch 0 fill with
        | -1 -> Listener.mark_closed listener.base
        | accepted -> commit listener segments accepted))

let flush_carried listener ~scratch =
  let length =
    min
      (String.length listener.carried - listener.carried_offset)
      (Bytes.length scratch)
  in
  Bytes.blit_string listener.carried listener.carried_offset scratch 0 length;
  match Listener.write listener.base scratch 0 length with
    | -1 -> Listener.mark_closed listener.base
    | accepted -> commit listener [Carried length] accepted

let flush_waiting t listener ~from ~scratch =
  if listener.carried_offset < String.length listener.carried then
    flush_carried listener ~scratch
  else (
    let snapshot = Atomic.get t.snapshot in
    Option.iter
      (join_at t listener snapshot)
      (Shared_stream.first_from snapshot.records from))

let flush t listener ~scratch =
  match listener.progress with
    | Prerolling preroll -> flush_preroll t listener preroll ~scratch
    | Waiting { from } -> flush_waiting t listener ~from ~scratch
    | Joined { offset } -> flush_stream t listener ~offset ~scratch

let join t ~head ~icy ~preroll base make =
  Mutex.protect t.lock (fun () ->
      match t.encoder with
        | None -> None
        | Some _ ->
            let listener =
              {
                base;
                icy;
                progress = Waiting { from = 0 };
                carried = head;
                carried_offset = 0;
                position = Icy.start;
              }
            in
            (match preroll with
              | Some data when data <> "" ->
                  listener.progress <- Prerolling { data; sent = 0 }
              | _ -> (
                  let tail = Store.tail t.store in
                  let snapshot = Atomic.get t.snapshot in
                  match start_point t snapshot ~tail ~burst:t.burst with
                    | `Joined candidate ->
                        let header, position =
                          entry t snapshot ~icy ~position:Icy.start candidate
                        in
                        listener.progress <-
                          Joined { offset = candidate.Shared_stream.offset };
                        listener.carried <- head ^ header;
                        listener.position <- position
                    | `Waiting from -> listener.progress <- Waiting { from }));
            Some
              (make
                 ~pending:(fun () -> pending t listener)
                 ~flush:(fun ~scratch -> flush t listener ~scratch)
                 ~teardown:ignore))
