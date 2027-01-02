type candidate = { page : Page.t; first : string }

type headers = {
  place : Player.place;
  serial : int;
  codec : string;
  others : string list;
  instance : Decoder.instance;
  packets : Depacketizer.t;
}

type t = Searching | Starting of candidate list | Headers of headers
type refusal = { reason : string; only_skeleton : bool; place : Player.place }

type outcome =
  | Continue of t
  | Opened of Player.t
  | Refused of refusal * [ `Consumed | `Again ]

let close = function
  | Headers { instance; _ } -> instance.close ()
  | Searching | Starting _ -> ()

let first_packet page =
  match Depacketizer.add (Depacketizer.create ()) page with
    | first :: _, _ -> first
    | [], _ -> ""

let skeleton = "skeleton"

let name_of decoders first =
  let starts_with prefix = String.starts_with ~prefix first in
  match
    List.find_opt (fun { Decoder.recognize; _ } -> recognize first) decoders
  with
    | Some { Decoder.name; _ } -> name
    | None when starts_with "\x80theora" -> "theora"
    | None when starts_with "fishead\000" -> skeleton
    | None -> "unknown"

let place candidates =
  {
    Player.start = (List.hd candidates).page.offset;
    serials = List.map (fun { page; _ } -> page.serial) candidates;
  }

let names decoders = List.map (fun { first; _ } -> name_of decoders first)

let refuse_all decoders candidates =
  let names = names decoders candidates in
  {
    reason = "no playable stream: " ^ String.concat ", " names;
    only_skeleton = List.for_all (( = ) skeleton) names;
    place = place candidates;
  }

let choose decoders candidates =
  List.find_map
    (fun candidate ->
      Option.map
        (fun decoder -> (candidate, decoder))
        (List.find_opt
           (fun { Decoder.recognize; _ } -> recognize candidate.first)
           decoders))
    candidates

let rec read_headers instance = function
  | [] -> `More
  | packet :: rest -> (
      match instance.Decoder.header packet with
        | `More -> read_headers instance rest
        | `Ready format -> `Ready (format, rest)
        | `Ready_before format -> `Ready (format, packet :: rest)
        | `Refused reason -> `Refused reason)

let refuse_headers headers reason page =
  headers.instance.close ();
  Refused ({ reason; only_skeleton = false; place = headers.place }, page)

let add_page headers (page : Page.t) =
  let packets, hole = Depacketizer.add headers.packets page in
  if hole then refuse_headers headers "damaged headers" `Consumed
  else (
    match read_headers headers.instance packets with
      | `Refused reason -> refuse_headers headers reason `Consumed
      | `More when page.eos ->
          refuse_headers headers "the stream ends in its headers" `Consumed
      | `More -> Continue (Headers headers)
      | `Ready (format, packets) ->
          let { place; serial; codec; others; instance; _ } = headers in
          let player =
            Player.create ~place ~serial ~codec ~others ~packets:headers.packets
              ~instance
              ~audio:
                (if packets = [] then Some (page.offset + Page.size page)
                 else None)
              format
          in
          Player.load player packets ~granule:(Page.known_granule page)
            ~eos:page.eos;
          Opened player)

let feed_headers headers (page : Page.t) =
  if page.bos then
    refuse_headers headers "another link starts in the headers" `Again
  else if page.serial = headers.serial then add_page headers page
  else Continue (Headers headers)

(* The pages that begin the link are all there. *)
let start decoders candidates page =
  let candidates = List.rev candidates in
  match choose decoders candidates with
    | None -> Refused (refuse_all decoders candidates, `Consumed)
    | Some (played, decoder) -> (
        let others = names decoders (List.filter (( != ) played) candidates) in
        let headers =
          {
            place = place candidates;
            serial = played.page.serial;
            codec = decoder.name;
            others;
            instance = decoder.create ();
            packets = Depacketizer.create ();
          }
        in
        match add_page headers played.page with
          | Continue (Headers headers) -> feed_headers headers page
          | Opened player ->
              if page.Page.serial = player.serial then
                Player.add_page player page;
              Opened player
          | outcome -> outcome)

let feed decoders opening (page : Page.t) =
  let candidate () = { page; first = first_packet page } in
  match opening with
    | Searching when page.bos -> Continue (Starting [candidate ()])
    | Searching -> Continue Searching
    | Starting candidates when page.bos ->
        Continue (Starting (candidate () :: candidates))
    | Starting candidates -> start decoders candidates page
    | Headers headers -> feed_headers headers page

let finish decoders opening =
  match opening with
    | Searching -> None
    | Starting candidates ->
        let candidates = List.rev candidates in
        let refusal = refuse_all decoders candidates in
        if choose decoders candidates = None then Some refusal
        else Some { refusal with reason = "the input ends in the headers" }
    | Headers { place; instance; _ } ->
        instance.close ();
        Some
          {
            reason = "the input ends in the headers";
            only_skeleton = false;
            place;
          }
