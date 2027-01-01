open Support

(* A call that keeps the lock stops the other threads, as it stops the collections of
   the other domains. The runtime itself only switches threads every 50 ms. *)
let calls_shared call =
  let turns = Atomic.make 0 in
  let stop = Atomic.make false in
  let thread =
    Thread.create
      (fun () ->
        while not (Atomic.get stop) do
          Atomic.incr turns;
          Thread.yield ()
        done)
      ()
  in
  let shared = ref 0 in
  for _ = 1 to 100 do
    let before = Atomic.get turns in
    call ();
    if Atomic.get turns > before then incr shared
  done;
  Atomic.set stop true;
  Thread.join thread;
  !shared

(* A loaded machine can be late to wake the thread up, so there are several tries. *)
let rec check name ~tries call =
  let shared = calls_shared call in
  if shared < 25 && tries > 1 then check name ~tries:(tries - 1) call
  else
    Check.that (shared >= 25) "%s: another thread ran in %d of 100 calls" name
      shared

(* One frame of libFLAC at its slowest is the longest of all calls. *)
let () =
  let config =
    {
      (Flac.default ~channels:8 ~sample_rate:96000) with
      bits_per_sample = 24;
      compression = 8;
    }
  in
  let encoder = Flac.Internal.Codec.create_encoder ~comments:[] config in
  let samples = Signal.noise 8 4096 in
  check "flac" ~tries:50 (fun () ->
      Flac.Internal.Codec.encode encoder samples 0 4096);
  Check.finish ()
