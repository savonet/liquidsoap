open Support

(* [changed_bytes CODEC]: random changes of a valid file, in a process of its own. *)
let () =
  let codec =
    List.find
      (fun (codec : Subject.codec) -> codec.name = Sys.argv.(1))
      Subject.all
  in
  let count =
    Option.fold ~none:400 ~some:int_of_string (Sys.getenv_opt "XIPH_FUZZ_COUNT")
  in
  let seed =
    Option.fold ~none:0 ~some:int_of_string (Sys.getenv_opt "XIPH_FUZZ_SEED")
  in
  let link channels =
    Subject.encode ~page_size:1500
      ~comments:[("TITLE", "hostile"); ("ARTIST", "x")]
      codec ~rate:48000
      (Signal.noise channels 12000)
  in
  let data = if codec.name = "native" then link 2 else link 2 ^ link 1 in
  let pages = if codec.name = "native" then [] else Pages.walk data in
  let state = Random.State.make [| seed; Hashtbl.hash codec.name |] in
  let random limit = Random.State.int state (max 1 limit) in
  let bytes_changed data =
    let bytes = Bytes.of_string data in
    (* The start is where the headers are. *)
    let range =
      if random 2 = 0 then min 300 (Bytes.length bytes) else Bytes.length bytes
    in
    for _ = 0 to random 8 do
      let at = random range in
      match random 3 with
        | 0 -> Bytes.set_uint8 bytes at (random 256)
        | 1 -> Bytes.set_uint8 bytes at 255
        | _ ->
            Bytes.set_uint8 bytes at
              (Bytes.get_uint8 bytes at lxor (1 lsl random 8))
    done;
    Bytes.to_string bytes
  in
  (* Checksums put right, so that the changes reach the codecs. *)
  let pages_changed () =
    String.concat ""
      (List.map
         (fun (page : Pages.t) ->
           let raw = Pages.raw data page in
           if random 4 > 0 then raw
           else (
             let raw = Bytes.of_string raw in
             let header = page.size - String.length page.body in
             for _ = 0 to random 4 do
               if random 4 = 0 then
                 Bytes.set_uint8 raw (5 + random 13) (random 256)
               else if page.body <> "" then
                 Bytes.set_uint8 raw
                   (header + random (min 400 (String.length page.body)))
                   (random 256)
             done;
             Pages.with_checksum (Bytes.to_string raw)))
         pages)
  in
  let changed () =
    match random 4 with
      | 0 -> bytes_changed data
      | 1 -> String.sub data 0 (random (String.length data))
      | _ when pages = [] -> bytes_changed data
      | _ -> pages_changed ()
  in
  let played = ref 0 in
  let allowed = function
    | Ogg.Library_error _ | Flac.Library_error _ -> true
    | exn -> Check.refused exn
  in
  for index = 1 to count do
    let data = changed () in
    let started = Unix.gettimeofday () in
    (match codec.open_reader data with
      | exception exn when allowed exn -> ()
      | exception exn ->
          Check.fail "case %d: create raised %s" index (Printexc.to_string exn)
      | reader -> (
          incr played;
          match
            ignore (Subject.play reader);
            ignore (reader.duration ());
            List.iter
              (fun time ->
                ignore (reader.seek time);
                ignore (reader.read ()))
              [0.1; 0.3; 0.]
          with
            | () -> reader.close ()
            | exception exn when allowed exn -> reader.close ()
            | exception exn ->
                Check.fail "case %d: raised %s" index (Printexc.to_string exn)));
    Check.that
      (Unix.gettimeofday () -. started < 20.)
      "case %d ends in time" index
  done;
  Check.that (!played > count / 5) "%d of %d were played" !played count;
  Check.finish ()
