open Support

(* Raises at the given call, once. *)
let fault_at call n = if n = call then raise (Double.Fault n)
let rec retry f = try f () with Double.Fault _ -> retry f

let data (codec : Subject.codec) =
  let link = Subject.encode ~page_size:2000 codec ~rate:48000 in
  let first = link (Signal.noise 1 15000) in
  if codec.name = "native" then first else first ^ link (Signal.noise 1 9000)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = data codec in
      let chunk = 700 in
      let whole = Subject.decode ~chunk codec data in
      let calls =
        let reader = codec.open_reader ~chunk data in
        ignore (Subject.play reader);
        reader.counters.calls
      in
      for call = 1 to calls do
        match codec.open_reader ~chunk ~hook:(fault_at call) data with
          | exception Double.Fault n ->
              Check.equal_int ~expected:call n "%s: fault in create" codec.name
          | exception exn ->
              Check.fail "%s: create raised %s" codec.name
                (Printexc.to_string exn)
          | reader ->
              let raised = ref 0 in
              let rec read () =
                try reader.read ()
                with Double.Fault n ->
                  Check.equal_int ~expected:call n "%s: the same" codec.name;
                  incr raised;
                  read ()
              in
              let played = Subject.play { reader with read } in
              Check.equal_int ~expected:1 !raised "%s: raised" codec.name;
              Check.that (played = whole) "%s: fault at %d, then same events"
                codec.name call
      done;
      (* Faults while searching, which move the input. *)
      let armed = ref max_int in
      let hook n =
        if n >= !armed then (
          armed := max_int;
          raise (Double.Fault n))
      in
      let middle = 8000. /. 48000. in
      let seek_calls =
        let reader = codec.open_reader ~chunk data in
        ignore (reader.duration ());
        let before = reader.counters.calls in
        ignore (reader.seek middle);
        reader.counters.calls - before
      in
      for call = 1 to seek_calls do
        let reader = codec.open_reader ~chunk ~hook data in
        let calls () = reader.counters.calls in
        if codec.name <> "native" then (
          armed := calls () + call;
          ignore (retry reader.duration);
          armed := max_int);
        armed := calls () + call;
        (match reader.seek middle with
          | _ -> Check.fail "%s: no fault at call %d" codec.name call
          | exception Double.Fault _ -> ());
        Check.raises Check.failed reader.read "%s: read after a failed seek"
          codec.name;
        Check.raises Check.failed reader.position
          "%s: position after a failed seek" codec.name;
        let time = reader.seek middle in
        Check.equal_int ~expected:8000
          (Float.to_int (Float.round (time *. 48000.)))
          "%s: seek again" codec.name;
        let { Subject.audio; _ } = Subject.play reader in
        let first = List.hd audio and expected = List.hd whole.audio in
        Check.that
          (Signal.distance first (Signal.sub expected 8000 7000)
          <= codec.tolerance)
          "%s: audio after the seek" codec.name
      done;
      if codec.name <> "native" then (
        let reader = codec.open_reader ~chunk ~hook data in
        ignore (reader.read ());
        ignore (reader.read ());
        let before = reader.position () in
        armed := reader.counters.calls + 5;
        Check.raises
          (function Double.Fault _ -> true | _ -> false)
          reader.duration "%s: fault in duration" codec.name;
        Check.that (reader.position () = before) "%s: position" codec.name;
        let rest = Subject.play reader in
        Check.that
          (Signal.length (List.nth rest.audio (List.length rest.audio - 1))
          = 9000)
          "%s: reading goes on after a fault in duration" codec.name))
    Subject.all;
  Check.finish ()
