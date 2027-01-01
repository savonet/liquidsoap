type info = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  total_samples : int64 option;
  vendor : string;
  comments : (string * string) list;
}

type event = Audio of float array array | Gap of int option | End

exception Not_flac

let () =
  Printexc.register_printer (function
    | Not_flac -> Some "Not a FLAC stream"
    | _ -> None)

(* [next] is the position of the next sample, and [origin] that of the first, both as
   frames number them. [events] are those ready, in order, and [first_frame] is the
   offset of the first. *)
type t = {
  guard : Contract.guard;
  source : Input.source;
  window : Input.window;
  info : info;
  frames : Frames.t;
  first_frame : int;
  mutable total : int option;
  mutable origin : int;
  mutable next : int;
  mutable from : int;
  mutable joining : bool;
  mutable events : event list;
  mutable ended : bool;
  mutable seek_interrupted : bool;
}

let need window length = if not (Input.ensure window length) then raise Not_flac

let rec discard window length =
  if length > 0 then (
    need window 1;
    let count = min length (Input.available window) in
    Input.drop window count;
    discard window (length - count))

let rec skip_id3 window =
  need window 4;
  if Input.sub window 0 3 = "ID3" then (
    need window 10;
    let size =
      List.fold_left
        (fun size index -> (size lsl 7) lor (Input.get window index land 0x7f))
        0 [6; 7; 8; 9]
    in
    let footer = if Input.get window 5 land 0x10 <> 0 then 10 else 0 in
    discard window (10 + size + footer);
    skip_id3 window)

let read_stream_info window =
  let content = String.length Metadata.marker + Metadata.header_length in
  let length = content + Metadata.stream_info_length in
  need window (String.length Metadata.marker);
  if Input.sub window 0 (String.length Metadata.marker) <> Metadata.marker then
    raise Not_flac;
  need window length;
  let header = Input.sub window 0 length in
  match Metadata.parse_header header (String.length Metadata.marker) with
    | `Stream_info, last, size when size = Metadata.stream_info_length -> (
        match Metadata.parse_stream_info header content with
          | None -> raise Not_flac
          | Some info ->
              Input.drop window length;
              (info, last))
    | _ -> raise Not_flac

(* Reads the blocks after STREAMINFO. They are damaged when one is not valid, or goes
   past the end: what follows its header is then left to be searched for frames. *)
let rec read_blocks window comments =
  need window Metadata.header_length;
  let kind, last, size =
    Metadata.parse_header (Input.sub window 0 Metadata.header_length) 0
  in
  Input.drop window Metadata.header_length;
  if kind = `Invalid || not (Input.ensure window size) then (comments, `Damaged)
  else (
    let comments =
      match (kind, comments) with
        | `Comments, None -> Some (Comments.parse (Input.sub window 0 size) 0)
        | _ -> comments
    in
    Input.drop window size;
    if last then (comments, `Whole) else read_blocks window comments)

let add_frame t { Frames.position; samples; _ } =
  let damaged = Frames.take_damage t.frames <> `None in
  let lost = position - t.next in
  if not t.joining then
    if lost > 0 then t.events <- t.events @ [Gap (Some lost)]
    else if damaged then t.events <- t.events @ [Gap None];
  t.joining <- false;
  let length = Array.length samples.(0) in
  let dropped = max 0 (min length (t.from - position)) in
  t.next <- position + length;
  if dropped < length then (
    let samples =
      if dropped = 0 then samples
      else
        Array.map
          (fun channel -> Array.sub channel dropped (length - dropped))
          samples
    in
    t.events <- t.events @ [Audio samples])

let end_stream t =
  t.ended <- true;
  let complete =
    match t.total with Some total -> t.next >= total | None -> false
  in
  if Frames.take_damage t.frames = `Damaged && not complete then
    t.events <- t.events @ [Gap None]

let next_frame t window =
  Frames.next t.frames ~codec:(Contract.codec t.guard) window

let advance t =
  match next_frame t t.window with
    | Some frame -> add_frame t frame
    | None -> end_stream t

(* The first frame says where the stream starts, unless something was lost
   before it. *)
let read_first_frame guard frames window ~damaged =
  match Frames.next frames ~codec:(Contract.codec guard) window with
    | None when damaged -> raise Not_flac
    | frame -> frame

let create input =
  let guard = Contract.guard () in
  let source = Input.source input in
  let window = Input.window source in
  skip_id3 window;
  let stream_info, last = read_stream_info window in
  let comments, blocks =
    if last then (None, `Whole) else read_blocks window None
  in
  let vendor, comments = Option.value ~default:("", []) comments in
  let first_frame = Input.offset window in
  let frames = Contract.library (fun () -> Frames.create stream_info) in
  let { Metadata.channels; sample_rate; bits_per_sample; total_samples; _ } =
    stream_info
  in
  match read_first_frame guard frames window ~damaged:(blocks = `Damaged) with
    | exception exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        Frames.close frames;
        Printexc.raise_with_backtrace exn backtrace
    | frame ->
        let damage = Frames.take_damage frames in
        let origin =
          match frame with
            | Some { position; _ } when damage = `None && blocks = `Whole ->
                position
            | _ -> 0
        in
        let t =
          {
            guard;
            source;
            window;
            info =
              {
                channels;
                sample_rate;
                bits_per_sample;
                total_samples = Option.map Int64.of_int total_samples;
                vendor;
                comments;
              };
            frames;
            first_frame;
            total = total_samples;
            origin;
            next = origin;
            from = 0;
            joining = false;
            events = [];
            ended = false;
            seek_interrupted = false;
          }
        in
        (match frame with
          | Some frame -> add_frame t frame
          | None ->
              t.ended <- true;
              if damage = `Damaged then t.events <- [Gap None]);
        t

let run t f =
  Contract.run t.guard (fun () ->
      if t.seek_interrupted then raise Contract.Failed;
      f ())

let info t = run t (fun () -> t.info)
let can_seek t = run t (fun () -> Input.can_seek t.source)

let rec next_event t =
  match t.events with
    | event :: events ->
        t.events <- events;
        event
    | [] when t.ended -> End
    | [] ->
        advance t;
        next_event t

let read t = run t (fun () -> next_event t)
let seconds t samples = float samples /. float t.info.sample_rate

let position_unchecked t =
  let ready =
    List.fold_left
      (fun count -> function
        | Audio samples -> count + Array.length samples.(0)
        | Gap _ | End -> count)
      0 t.events
  in
  seconds t (max 0 (t.next - ready - t.origin))

let position t = run t (fun () -> position_unchecked t)
let duration t = run t (fun () -> Option.map (seconds t) t.total)
let max_scan = 65536

(* Offset of a frame that is not after the target, and close to the last such. *)
let rec narrow t ~low ~high target =
  if high - low <= max_scan then low
  else (
    let middle = low + ((high - low) / 2) in
    let window = Input.window t.source in
    Input.goto window middle;
    match next_frame t window with
      | Some { offset; position; _ } when offset < high && position <= target ->
          narrow t ~low:offset ~high target
      | _ -> narrow t ~low ~high:middle target)

let restart_at t offset ~from =
  Input.goto t.window offset;
  ignore (Frames.take_damage t.frames);
  t.from <- from;
  t.joining <- true;
  t.events <- [];
  t.ended <- false

let rec settle t =
  match t.events with
    | Audio _ :: _ -> ()
    | _ :: events ->
        t.events <- events;
        settle t
    | [] when t.ended -> ()
    | [] ->
        advance t;
        settle t

let seek t time =
  Contract.run t.guard (fun () ->
      if Float.is_nan time then invalid_arg "seek to nan";
      if not (Input.can_seek t.source) then raise Input.Not_seekable;
      t.seek_interrupted <- true;
      let rate = float t.info.sample_rate in
      let sample =
        Float.to_int (Float.min 1e17 (Float.round (Float.max 0. time *. rate)))
      in
      (match t.total with
        | Some total when sample >= total ->
            t.events <- [];
            t.ended <- true;
            t.next <- t.origin + total
        | _ ->
            let target = t.origin + sample in
            let low =
              narrow t ~low:t.first_frame ~high:(Input.length t.source) target
            in
            restart_at t low ~from:target;
            settle t;
            if t.events = [] then t.total <- None);
      t.seek_interrupted <- false;
      position_unchecked t)

let close t = Contract.close t.guard (fun () -> Frames.close t.frames)
