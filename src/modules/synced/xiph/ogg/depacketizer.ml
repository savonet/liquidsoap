type t = {
  mutable expected : int option;
  partial : Buffer.t;
  mutable state : [ `Between | `Inside | `Dropping ];
}

let max_packet_size = 32 * 1024 * 1024

let create () =
  { expected = None; partial = Buffer.create 256; state = `Between }

let add t (page : Page.t) =
  let hole = ref false in
  let damaged () =
    hole := true;
    Buffer.reset t.partial
  in
  let follows =
    match t.expected with None -> true | Some number -> number = page.number
  in
  t.expected <- Some ((page.number + 1) land 0xffffffff);
  (match (t.state, page.continued) with
    | `Between, false -> if not follows then hole := true
    | `Inside, true when follows -> ()
    | `Dropping, true when follows -> ()
    | _, true ->
        damaged ();
        t.state <- `Dropping
    | _, false ->
        damaged ();
        t.state <- `Between);
  let packets = ref [] in
  let position = ref 0 in
  String.iter
    (fun size ->
      let size = Char.code size in
      if t.state <> `Dropping then (
        Buffer.add_substring t.partial page.body !position size;
        t.state <- `Inside;
        if Buffer.length t.partial > max_packet_size then (
          damaged ();
          t.state <- `Dropping));
      position := !position + size;
      if size < 255 then (
        if t.state = `Inside then (
          packets := Buffer.contents t.partial :: !packets;
          Buffer.clear t.partial);
        t.state <- `Between))
    page.segments;
  (List.rev !packets, !hole)
