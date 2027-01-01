open Support

let in_thread f =
  let result = ref None in
  Thread.join (Thread.create (fun () -> result := Some (f ())) ());
  Option.get !result

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 (Signal.noise 2 200000) in
      let whole = Subject.decode codec data in
      let caller = ref (-1) in
      let hook _ =
        Check.equal_int ~expected:!caller
          (Thread.id (Thread.self ()))
          "%s: the calling thread" codec.name
      in
      let call f =
        in_thread (fun () ->
            caller := Thread.id (Thread.self ());
            f ())
      in
      let reader = call (fun () -> codec.open_reader ~chunk:300 ~hook data) in
      let read () = call reader.read in
      let played = Subject.play { reader with read } in
      Check.that (played = whole) "%s: a thread for each read" codec.name;
      let before = Memory.resident () in
      let writer = codec.create ~channels:2 ~rate:48000 () in
      let samples = Signal.silence 2 100 in
      for _ = 1 to 1000 do
        ignore (in_thread (fun () -> writer.encode samples 0 100))
      done;
      Check.that
        (Memory.resident () - before < 60_000_000)
        "%s: memory after 1000 threads" codec.name;

      (* From its own callback. *)
      let self = ref None in
      let busy = ref 0 in
      let hook _ =
        Option.iter
          (fun (reader : Subject.reader) ->
            let check name f =
              incr busy;
              Check.raises Check.busy f "%s: %s from a callback" codec.name name
            in
            check "read" reader.read;
            check "position" reader.position;
            check "seek" (fun () -> reader.seek 0.);
            check "close" reader.close)
          !self
      in
      let reader = codec.open_reader ~chunk:300 ~hook data in
      self := Some reader;
      let played = Subject.play reader in
      Check.that (!busy > 0) "%s: callbacks ran" codec.name;
      Check.that (played = whole) "%s: not disturbed" codec.name;

      (* From another thread, while the input blocks. *)
      let started = Semaphore.Binary.make false in
      let release = Semaphore.Binary.make false in
      let blocking = ref false in
      let hook _ =
        if !blocking then (
          blocking := false;
          Semaphore.Binary.release started;
          Semaphore.Binary.acquire release)
      in
      let reader = codec.open_reader ~chunk:300 ~hook data in
      blocking := true;
      let thread = Thread.create (fun () -> ignore (Subject.play reader)) () in
      Semaphore.Binary.acquire started;
      Check.raises Check.busy reader.read "%s: two threads at once" codec.name;
      Semaphore.Binary.release release;
      Thread.join thread)
    Subject.all;
  Check.finish ()
