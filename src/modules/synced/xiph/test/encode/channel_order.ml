open Support

let loudest ~rate channel count =
  let energies =
    List.init count (fun i -> Signal.energy ~rate channel (Signal.frequency i))
  in
  let largest = List.fold_left Float.max 0. energies in
  Option.get (List.find_index (( = ) largest) energies)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      for channels = 1 to codec.max_channels do
        let samples = Signal.tone ~level:0.3 channels 48000 in
        let data = Subject.encode codec ~rate:48000 samples in
        let suffix = if codec.name = "native" then ".flac" else ".ogg" in
        let check where audio =
          Array.iteri
            (fun index channel ->
              Check.equal_int ~expected:index
                (loudest ~rate:48000 channel channels)
                "%s, %d channels, %s: content of channel %d" codec.name channels
                where index)
            audio
        in
        check "here" (Subject.only_audio codec (Subject.decode codec data));
        check "elsewhere" (Reference.decode ~suffix ~channels data)
      done)
    Subject.all;
  Check.finish ()
