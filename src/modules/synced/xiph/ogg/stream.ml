type event =
  | Link of Player.t
  | Refused of Opening.refusal
  | Player of Player.event

type stage = Opening of Opening.t | Playing of Player.t | Over

type t = {
  guard : Contract.guard;
  decoders : Decoder.t list;
  pages : Page_reader.t;
  mutable stage : stage;
  mutable torn : bool;
  mutable base : float;
  mutable events : (event * float) list;
}

let create ?limit guard source decoders =
  {
    guard;
    decoders;
    pages = Page_reader.create ?limit source;
    stage = Opening Opening.Searching;
    torn = false;
    base = 0.;
    events = [];
  }

let close_stage t =
  match t.stage with
    | Opening opening -> Opening.close opening
    | Playing player -> Player.close player
    | Over -> ()

let set_stage t stage =
  t.stage <- stage;
  t.torn <- false

let stop t ~base =
  close_stage t;
  set_stage t Over;
  t.events <- [];
  t.base <- base

let goto t offset ~base =
  stop t ~base;
  set_stage t (Opening Opening.Searching);
  Page_reader.goto t.pages offset

let time t (player : Player.t) samples =
  t.base +. (float samples /. float player.format.sample_rate)

let position t =
  match t.stage with
    | Playing player -> time t player (Player.position player)
    | Opening _ | Over -> t.base

let push t events = t.events <- t.events @ events

let push_played t player =
  List.iter (fun (event, samples) ->
      push t [(Player event, time t player samples)])

let finish_player t player stage =
  push_played t player (Option.to_list (Player.finish player ~torn:t.torn));
  t.base <- position t;
  Player.close player;
  set_stage t stage

let rec open_link t opening page =
  match Opening.feed t.decoders opening page with
    | Continue opening -> t.stage <- Opening opening
    | Opened player ->
        set_stage t (Playing player);
        push t [(Link player, t.base)]
    | Refused (refusal, page_use) ->
        set_stage t (Opening Opening.Searching);
        push t [(Refused refusal, t.base)];
        if page_use = `Again then open_link t Opening.Searching page

let add_page t player (page : Page.t) torn =
  t.torn <- t.torn || torn;
  if page.bos then (
    finish_player t player (Opening Opening.Searching);
    open_link t Opening.Searching page)
  else if page.serial = player.Player.serial then (
    t.torn <- false;
    Player.add_page player page)

(* Everything but reading pages runs under [codec], so that only an exception of
   the input leaves the stream usable. *)
let advance t =
  let codec f = Contract.codec t.guard f in
  match t.stage with
    | Over -> ()
    | Playing player when Player.has_packets player ->
        codec (fun () -> push_played t player (Player.step player))
    | Playing player when Player.ended player ->
        codec (fun () -> finish_player t player (Opening Opening.Searching))
    | Playing player -> (
        match Page_reader.next t.pages with
          | Some (page, torn) -> codec (fun () -> add_page t player page torn)
          | None ->
              t.torn <- t.torn || Page_reader.torn t.pages;
              codec (fun () -> finish_player t player Over))
    | Opening opening -> (
        match Page_reader.next t.pages with
          | Some (page, _) -> codec (fun () -> open_link t opening page)
          | None ->
              codec (fun () ->
                  let refusal = Opening.finish t.decoders opening in
                  set_stage t Over;
                  Option.iter
                    (fun refusal -> push t [(Refused refusal, t.base)])
                    refusal))

let rec next t =
  match (t.events, t.stage) with
    | event :: events, _ ->
        t.events <- events;
        Some event
    | [], Over -> None
    | [], _ ->
        advance t;
        next t

let push_back t event = t.events <- event :: t.events

let move t player offset ~base =
  set_stage t (Playing player);
  t.events <- [];
  t.base <- base;
  Page_reader.goto t.pages offset
