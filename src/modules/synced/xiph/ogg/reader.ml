type link = {
  codec : string;
  channels : int;
  sample_rate : int;
  vendor : string;
  comments : (string * string) list;
  others : string list;
}

type event =
  | Link of link
  | Audio of float array array
  | Gap of int option
  | Skipped of string
  | End

exception Not_ogg
exception Unsupported of string

let () =
  Printexc.register_printer (function
    | Not_ogg -> Some "Not an Ogg stream"
    | Unsupported reason -> Some ("Unsupported Ogg stream: " ^ reason)
    | _ -> None)

type t = {
  guard : Contract.guard;
  source : Input.source;
  stream : Stream.t;
  mutable link : link;
  mutable reported : int option;
  mutable index : Index.t option;
  mutable seek_interrupted : bool;
}

let probe_size = Page.max_size

let describe (player : Player.t) =
  let { Decoder.channels; sample_rate; vendor; comments; _ } = player.format in
  {
    codec = player.codec;
    channels;
    sample_rate;
    vendor;
    comments;
    others = player.others;
  }

let rec first_link stream =
  match Stream.next stream with
    | Some ((Stream.Link player, _) as event) ->
        Stream.push_back stream event;
        describe player
    | Some (Stream.Refused { only_skeleton = true; _ }, _) -> first_link stream
    | Some (Stream.Refused { reason; _ }, _) -> raise (Unsupported reason)
    | Some (Stream.Player _, _) -> assert false
    | None ->
        if Page_reader.started stream.pages then
          raise (Unsupported "no link starts")
        else raise Not_ogg
    | exception Page_reader.Limit -> raise Not_ogg

let create ~decoders input =
  let guard = Contract.guard () in
  let source = Input.source input in
  let stream = Stream.create ~limit:probe_size guard source decoders in
  match first_link stream with
    | link ->
        {
          guard;
          source;
          stream;
          link;
          reported = None;
          index = None;
          seek_interrupted = false;
        }
    | exception exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        Stream.stop stream ~base:0.;
        Printexc.raise_with_backtrace exn backtrace

let run t f =
  Contract.run t.guard (fun () ->
      if t.seek_interrupted then raise Contract.Failed;
      f ())

let link t = run t (fun () -> t.link)
let can_seek t = run t (fun () -> Input.can_seek t.source)

let rec read t =
  match Stream.next t.stream with
    | None -> End
    | Some (Player (Audio samples), _) -> Audio samples
    | Some (Player (Gap samples), _) -> Gap samples
    | Some (Refused { reason; _ }, _) -> Skipped reason
    | Some (Link player, _) ->
        let { Player.start; _ } = player.place in
        if t.reported = Some start then read t
        else (
          t.reported <- Some start;
          t.link <- describe player;
          Link t.link)

let read t = run t (fun () -> read t)

let position t =
  List.find_map
    (function Stream.Player (Player.Audio _), time -> Some time | _ -> None)
    t.stream.events
  |> Option.value ~default:(Stream.position t.stream)

let index t =
  match t.index with
    | Some index -> index
    | None ->
        let index = Index.build t.guard t.source t.stream.decoders in
        t.index <- Some index;
        index

let duration t =
  run t (fun () ->
      if Input.can_seek t.source then Some (index t).duration else None)

(* The player of that link, its headers read, and its link event left out. *)
let player_of t { Index.start; base; _ } =
  match t.stream.stage with
    | Playing player when player.place.start = start -> player
    | _ -> (
        Stream.goto t.stream start ~base;
        match Stream.next t.stream with
          | Some (Link player, _) -> player
          | _ -> raise (Contract.Library_error "the input has changed"))

let enter t link (playable : Index.playable) sample =
  let pages = Page_reader.create t.source in
  let granule = playable.origin + sample in
  let entry =
    Index.entry_page pages link playable (granule - playable.format.pre_roll)
  in
  let player =
    match (entry, playable.audio) with
      | Some offset, _ ->
          let player = player_of t link in
          Player.join player ~origin:playable.origin;
          Stream.move t.stream player offset ~base:link.base;
          player
      | None, Some offset ->
          let player = player_of t link in
          Player.rewind player;
          Stream.move t.stream player offset ~base:link.base;
          player
      | None, None ->
          Stream.stop t.stream ~base:link.base;
          player_of t link
  in
  Player.drop_before player granule;
  player

(* Goes on to the first audio. What was lost before it is not to be reported. *)
let rec settle t skipped =
  match Stream.next t.stream with
    | None -> List.iter (Stream.push_back t.stream) skipped
    | Some (Player (Gap _), _) -> settle t skipped
    | Some ((Player (Audio _), _) as event) ->
        List.iter (Stream.push_back t.stream) (event :: skipped)
    | Some event -> settle t (event :: skipped)

let position_unchecked = position
let position t = run t (fun () -> position_unchecked t)

let seek t time =
  Contract.run t.guard (fun () ->
      if Float.is_nan time then invalid_arg "seek to nan";
      if not (Input.can_seek t.source) then raise Input.Not_seekable;
      t.seek_interrupted <- true;
      let index = index t in
      (match Index.locate index time with
        | None -> Stream.stop t.stream ~base:index.duration
        | Some (link, playable, sample) ->
            let player = enter t link playable sample in
            settle t [(Stream.Link player, link.base)]);
      t.seek_interrupted <- false;
      position_unchecked t)

let close t = Contract.close t.guard (fun () -> Stream.stop t.stream ~base:0.)
