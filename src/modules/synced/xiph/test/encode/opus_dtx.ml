open Support

let () =
  let length = 48000 * 5 in
  List.iter
    (fun (application, sample_rate) ->
      let config =
        {
          (Opus.default ~channels:1 ~sample_rate) with
          dtx = true;
          application;
          signal = Some `Voice;
          bitrate = `Bits_per_second 16000;
        }
      in
      let writer = Ogg.Writer.create (Opus.encoder config) in
      let count = length * sample_rate / 48000 in
      let samples = Signal.silence 1 count in
      let data = (Ogg.Writer.encode writer samples 0 count).data in
      let data = data ^ (Ogg.Writer.finish writer).data in
      let pages = Pages.walk data in
      let packets = List.filteri (fun i _ -> i >= 2) (Pages.packets pages) in
      let short = List.filter (fun p -> String.length p <= 2) packets in
      Check.that (short <> []) "%d Hz: some packets are of 2 bytes" sample_rate;
      let last = List.nth pages (List.length pages - 1) in
      let covered = List.length packets * 960 in
      let position = Int64.to_int last.granulepos in
      Check.that
        (position <= covered && covered - position < 960)
        "%d Hz: %d samples of packets for %d" sample_rate covered position;
      let played = Subject.decode Subject.opus data in
      Subject.check_summary
        ~expected:[`Link ("opus", 1, 48000); `Audio length]
        played.summary "%d Hz" sample_rate)
    [(`Voip, 16000); (`Voip, 48000); (`Audio, 8000)];
  Check.finish ()
