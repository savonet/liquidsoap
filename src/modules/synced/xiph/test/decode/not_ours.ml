open Support

let () =
  let junk =
    String.init 1_000_000 (fun index -> Char.chr (index * 7 land 0xff))
  in
  let mp3 = "\xff\xfb\x90\x00" ^ junk in
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun (name, data) ->
          let read = ref 0 in
          (match codec.open_reader ~hook:(fun n -> read := n) data with
            | _ -> Check.fail "%s: %s was accepted" codec.name name
            | exception exn ->
                Check.that (Check.refused exn) "%s: %s raises %s" codec.name
                  name (Printexc.to_string exn));
          (* Reads are of 8192 bytes, and a page is at most 65307. *)
          Check.that (!read <= 20) "%s: %s took %d reads" codec.name name !read)
        [("nothing", ""); ("junk", junk); ("mp3", mp3); ("OggS alone", "OggS")];
      let writer =
        codec.create
          ~comments:[("TITLE", String.make 300 'x')]
          ~channels:1 ~rate:48000 ()
      in
      ignore (writer.encode (Signal.noise 1 10000) 0 10000);
      let header = writer.header () in
      for length = 0 to String.length header - 1 do
        Check.raises Check.refused
          (fun () -> codec.open_reader (String.sub header 0 length))
          "%s: cut at %d of its headers" codec.name length
      done;
      let reader = codec.open_reader header in
      Check.that
        ((Subject.play reader).audio = [])
        "%s: headers alone" codec.name)
    Subject.all;
  (* A page that starts at the last place where it is looked for. *)
  let data = Subject.encode Subject.opus ~rate:48000 (Signal.noise 1 1000) in
  let after length = String.make length 'x' ^ data in
  Check.that
    ((Subject.decode Subject.opus (after 65306)).audio <> [])
    "a page after 65306 bytes";
  Check.raises (( = ) Ogg.Reader.Not_ogg)
    (fun () -> Subject.decode Subject.opus (after 65307))
    "a page after 65307 bytes";
  Check.finish ()
