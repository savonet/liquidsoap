(** Streams made by putting pages together. *)

let walk = Pages.walk

(** The pages of a link that come first, and the others. *)
let split pages = List.partition Pages.bos pages

let data_of data pages = String.concat "" (List.map (Pages.raw data) pages)

(** A stream of packets that no decoder knows, as pages: the first, then
    [count]. *)
let other_stream ?(first = "\x80other") ?(size = 500) ~serial count =
  let page ?flags number packets =
    Pages.of_packets ?flags ~granulepos:(Int64.of_int number) ~serial ~number
      packets
  in
  ( page ~flags:2 0 [first],
    List.init count (fun index ->
        page
          ~flags:(if index = count - 1 then 4 else 0)
          (index + 1)
          [String.make size 'z']) )

(** Puts other streams beside the one of [data], a page of each in turn. *)
let beside ?(before = []) ?(after = []) data =
  let first, rest = split (walk data) in
  let firsts = List.map fst in
  let rec weave pages others =
    match (pages, others) with
      | [], others -> List.concat others
      | page :: pages, others ->
          let heads = List.filter_map (fun l -> List.nth_opt l 0) others in
          let tails =
            List.filter_map (function _ :: l -> Some l | [] -> None) others
          in
          (Pages.raw data page :: heads) @ weave pages tails
  in
  String.concat ""
    (firsts before
    @ List.map (Pages.raw data) first
    @ firsts after
    @ weave rest (List.map snd (before @ after)))

let chained ~rate codec parts =
  String.concat "" (List.map (Subject.encode codec ~rate) parts)
