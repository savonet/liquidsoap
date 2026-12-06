(* Conformance check of spec/encoder-packed-audio.md §2: a split's time is the
   duration of the codec frames written before it, whatever the encoder holds
   back. *)

let checks = ref 0

let check name cond =
  incr checks;
  if not cond then failwith ("check failed: " ^ name)

let samplerate = 48000

(* ADTS, AAC-LC, 48 kHz, stereo, 16 bytes. *)
let adts_frame = "\xff\xf1\x4c\x80\x02\x1f\xfc" ^ String.make 9 '\000'

(* MPEG-1 Layer III, 128 kbps, 48 kHz: 384 bytes. *)
let mp3_frame = "\xff\xfb\x94\x44" ^ String.make 380 '\000'

(* Emits whole frames of [samples] each and holds the remainder of its input,
   returned in 3-byte pieces so that headers straddle calls. *)
let fake_encoder ~frame ~samples ~emitted : Encoder.encoder =
  let pending = ref 0 in
  let pieces s =
    Strings.of_list
      (List.init
         ((String.length s / 3) + 1)
         (fun i -> String.sub s (i * 3) (min 3 (String.length s - (i * 3)))))
  in
  {
    encode_metadata = (fun _ -> ());
    header = (fun () -> Strings.empty);
    encode =
      (fun f ->
        pending := !pending + Frame.audio_of_main (Frame.position f);
        let n = !pending / samples in
        pending := !pending - (n * samples);
        emitted := !emitted + (n * samples);
        pieces (String.concat "" (List.init n (fun _ -> frame))));
    access_points = None;
    stop = (fun () -> Strings.empty);
    bitrate = (fun () -> None);
    restart_offset = (fun () -> None);
  }

let run name ~frame ~samples =
  let emitted = ref 0 in
  let hls =
    Hls_packed.make
      ~format:
        (Encoder.Shine
           {
             Shine_format.channels = 2;
             samplerate = `Setting `Audio_rate;
             bitrate = 128;
             quality = None;
             id3v2 = `Default;
           })
      (fake_encoder ~frame ~samples ~emitted)
  in
  let length = Lazy.Mutexed.force Frame.size in
  let f () = Frame.create ~length Frame.Fields.empty in
  hls.set_offset 0;
  ignore (hls.init_encode ~boundary:0 (f ()));
  let main_rate = Lazy.Mutexed.force Frame.main_rate in
  for _ = 1 to 500 do
    let expected = !emitted * main_rate / samplerate in
    match hls.split_encode ~boundary:0 (f ()) with
      | Encoder.Split { time } :: _ ->
          if time <> expected then
            Printf.printf "%s: split at %d, frames written end at %d\n" name
              time expected;
          check
            (name ^ ": split time is the written frames' end")
            (time = expected)
      | _ -> check (name ^ ": split first") false
  done

let () =
  Frame_settings.conf_audio_samplerate#set samplerate;
  Frame_settings.lazy_config_eval := true;
  run "adts" ~frame:adts_frame ~samples:1024;
  run "mp3" ~frame:mp3_frame ~samples:1152;
  if !checks <> 1000 then failwith "not every check ran";
  Printf.printf "packed_split: %d checks passed\n" !checks
