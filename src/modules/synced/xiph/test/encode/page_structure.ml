open Support

(* Index of the last header packet. *)
let header_packets name packets =
  match name with
    | "vorbis" -> 3
    | "opus" -> 2
    | _ ->
        let is_last packet = Char.code packet.[0] land 0x80 <> 0 in
        let rec count index = function
          | packet :: _ when is_last packet -> index + 1
          | _ :: packets -> count (index + 1) packets
          | [] -> Check.fail "no last FLAC block"
        in
        count 1 (List.tl packets)

let check name data =
  let pages =
    try Pages.walk data
    with Pages.Not_a_page offset -> Check.fail "%s: no page at %d" name offset
  in
  let count = List.length pages in
  let audio = ref false in
  List.iteri
    (fun index (page : Pages.t) ->
      let last = index = count - 1 in
      Check.that page.checksum_ok "%s: checksum of page %d" name index;
      Check.equal_int ~expected:index page.number "%s: number" name;
      Check.that (Pages.bos page = (index = 0)) "%s: BOS of %d" name index;
      Check.that (Pages.eos page = last) "%s: EOS of %d" name index;
      if page.granulepos > 0L then audio := true;
      (* Those of the headers are at 0. *)
      Check.that
        (if !audio then page.granulepos = -1L = (Pages.packets_ending page = 0)
         else page.granulepos = 0L || page.granulepos = -1L)
        "%s: position of %d" name index)
    pages;
  let first = List.hd pages and last = List.nth pages (count - 1) in
  Check.equal_int ~expected:1
    (Pages.packets_ending first)
    "%s: the first packet is alone" name;
  Check.that
    (Pages.packets_ending last > 0)
    "%s: the last page has a packet" name;
  pages

(* Audio starts on a page of its own when the headers end with one. *)
let check_headers codec name pages =
  let headers = header_packets codec (Pages.packets pages) in
  let rec skip count = function
    | (page : Pages.t) :: pages when count > 0 ->
        let count = count - Pages.packets_ending page in
        Check.that (count >= 0) "%s: no audio with the headers" name;
        if count = 0 then
          Check.that
            (List.nth page.segments (List.length page.segments - 1) < 255)
            "%s: no start of audio with the headers" name;
        skip count pages
    | pages -> pages
  in
  match skip headers pages with
    | page :: _ ->
        Check.that (not (Pages.continued page)) "%s: audio starts a page" name
    | [] -> Check.fail "%s: no audio" name

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun size ->
          List.iter
            (fun page_size ->
              let name =
                Printf.sprintf "%s, comments of %d, pages of %d" codec.name size
                  page_size
              in
              let comments = [("TITLE", String.make size 'x')] in
              let samples = Signal.noise ~level:1. 2 30000 in
              let data =
                Subject.encode ~page_size ~comments codec ~rate:48000 samples
              in
              check_headers codec.name name (check name data);
              let played = Subject.decode codec data in
              ignore (Subject.only_audio codec played);
              Check.that
                ((List.hd played.links).comments = comments)
                "%s: comments" name)
            [1; 4096; 65025])
        [100; 255; 4000; 65000; 65025; 100000])
    Subject.in_ogg;
  Check.finish ()
