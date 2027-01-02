type playable = {
  format : Decoder.format;
  serial : int;
  audio : int option;
  origin : int;
  length : int;
}

type link = {
  start : int;
  stop : int;
  base : float;
  playable : playable option;
}

type t = { links : link list; duration : float }

let is_audio_end ~serial (page : Page.t) =
  page.serial = serial && Page.ends_packet page
  && Page.known_granule page <> None

(* Counts packets until a page says where the stream starts. *)
let rec settle stream (player : Player.t) ~stop =
  Player.skim player;
  let pages = stream.Stream.pages in
  if
    player.timeline.clock = `Floating
    && (not (Player.ended player))
    && Page_reader.offset pages < stop
  then (
    match Page_reader.next pages with
      | Some (page, _) when page.offset < stop && not page.bos ->
          if page.serial = player.serial then
            Contract.codec stream.guard (fun () -> Player.add_page player page);
          settle stream player ~stop
      | _ -> ())

let measure stream player ~start ~stop =
  settle stream player ~stop;
  let { Player.timeline = { origin; clock; next; _ }; serial; format; audio; _ }
      =
    player
  in
  let from = Option.value ~default:start audio in
  let granule =
    if clock = `Floating then next
    else
      Page_search.last_two stream.Stream.pages ~from ~before:stop
        (is_audio_end ~serial)
      |> List.filter_map Page.known_granule
      |> List.fold_left max origin
  in
  { format; serial; audio; origin; length = max 0 (granule - origin) }

let seconds { format; length; _ } = float length /. float format.sample_rate

let build guard source decoders =
  let stream = Stream.create guard source decoders in
  let pages = stream.pages in
  let size = Input.length source in
  let last_serial =
    Option.map
      (fun page -> page.Page.serial)
      (Page_search.last pages ~from:0 ~before:size (fun _ -> true))
  in
  let stop_of { Player.start; serials } =
    let inside (page : Page.t) = List.mem page.serial serials in
    if List.exists (fun serial -> Some serial = last_serial) serials then size
    else (
      match Page_search.first_outside pages ~from:start ~before:size inside with
        | Some page -> page.offset
        | None -> size)
  in
  let rec build offset base links =
    Stream.goto stream offset ~base;
    match Stream.next stream with
      | None | Some (Player _, _) -> { links = List.rev links; duration = base }
      | Some (Refused { place; _ }, _) ->
          let stop = stop_of place in
          add { start = place.start; stop; base; playable = None } links
      | Some (Link player, _) ->
          let { Player.start; _ } = player.place in
          let after_headers = Page_reader.offset pages in
          let stop = stop_of player.place in
          Page_reader.goto pages after_headers;
          let playable = measure stream player ~start ~stop in
          add { start; stop; base; playable = Some playable } links
  and add link links =
    let length = Option.fold ~none:0. ~some:seconds link.playable in
    build link.stop (link.base +. length) (link :: links)
  in
  Fun.protect
    ~finally:(fun () -> Stream.stop stream ~base:0.)
    (fun () -> build 0 0. [])

let rec locate links time =
  match links with
    | [] -> None
    | ({ playable = Some playable; base; _ } as link) :: links ->
        let sample =
          Float.to_int
            (Float.round ((time -. base) *. float playable.format.sample_rate))
        in
        if sample < playable.length then Some (link, playable, max 0 sample)
        else locate links time
    | _ :: links -> locate links time

let locate { links; duration } time =
  if time >= duration then None else locate links (Float.max 0. time)

(* The page before the last that is early enough, so that the packets which end on
   that one are whole. *)
let entry_page pages { start; stop; _ } { serial; audio; _ } granule =
  let from = Option.value ~default:start audio in
  let accept (page : Page.t) = is_audio_end ~serial page && not page.eos in
  let below page = Option.get (Page.known_granule page) <= granule in
  Option.bind (Page_search.last_below pages ~from ~before:stop accept below)
    (fun page ->
      Option.map
        (fun page -> page.Page.offset)
        (Page_search.last pages ~from ~before:page.offset accept))
