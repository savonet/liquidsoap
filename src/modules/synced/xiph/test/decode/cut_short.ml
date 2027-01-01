open Support

(* Every length would take too long past the headers of small files. *)
let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let writer = codec.create ~page_size:500 ~channels:1 ~rate:48000 () in
      let data = writer.encode (Signal.noise 1 20000) 0 20000 in
      let header = String.length (writer.header ()) in
      let data = data ^ writer.finish () in
      let length = ref header in
      while !length < String.length data do
        let cut = String.sub data 0 !length in
        let reader = codec.open_reader cut in
        let { Subject.summary; _ } = Subject.play reader in
        (match summary with
          | [`Link _] | [`Link _; `Audio _] -> Check.that true "%d" !length
          | summary ->
              Check.fail "%s cut at %d: %s" codec.name !length
                (Subject.describe summary));
        let reads = reader.counters.reads_after_end in
        ignore (Subject.play reader);
        Check.equal_int ~expected:reads reader.counters.reads_after_end
          "%s cut at %d: no read after the end" codec.name !length;
        length := !length + 13
      done)
    Subject.all;
  Check.finish ()
