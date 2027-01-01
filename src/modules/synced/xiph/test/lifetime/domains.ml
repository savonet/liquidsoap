open Support

let round_trip (codec, seed) =
  let samples = Signal.noise ~seed 2 30000 in
  let data = Subject.encode ~cut:(fun _ -> 1111) codec ~rate:48000 samples in
  (Subject.decode codec data).audio

let () =
  let work =
    List.concat_map
      (fun codec -> List.init 4 (fun seed -> (codec, seed)))
      Subject.all
  in
  let alone = List.map round_trip work in
  let count = 6 in
  let together =
    List.init count (fun _ ->
        Domain.spawn (fun () -> List.init 4 (fun _ -> List.map round_trip work)))
  in
  List.iteri
    (fun index domain ->
      List.iter
        (fun result ->
          Check.that (result = alone) "domain %d gets what one alone gets" index)
        (Domain.join domain))
    together;
  Check.finish ()
