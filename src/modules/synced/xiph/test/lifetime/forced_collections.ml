open Support

(* Dropped objects and fresh ones, with collections in each callback and from another
   domain. *)
let () =
  let stop = Atomic.make false in
  let domain =
    Domain.spawn (fun () ->
        while not (Atomic.get stop) do
          ignore (Sys.opaque_identity (Array.init 1000 (fun i -> [i])));
          Gc.minor ();
          Gc.full_major ();
          Unix.sleepf 0.0005
        done)
  in
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 2 5000 in
      let data = Subject.encode codec ~rate:48000 samples in
      let whole = Subject.decode codec data in
      for index = 1 to 500 do
        let encoded =
          Subject.encode
            ~cut:(fun call ->
              if call mod 2 = 0 then Gc.minor ();
              1500)
            codec ~rate:48000 samples
        in
        Check.equal_int ~expected:(String.length data) (String.length encoded)
          "%s: bytes of stream %d" codec.name index;
        let hook call =
          if call mod 4 = 0 then Gc.full_major () else Gc.minor ()
        in
        let played =
          Subject.play (codec.open_reader ~chunk:2000 ~hook encoded)
        in
        Check.that (played = whole) "%s: audio of stream %d" codec.name index
      done)
    Subject.all;
  Atomic.set stop true;
  Domain.join domain;
  Check.finish ()
