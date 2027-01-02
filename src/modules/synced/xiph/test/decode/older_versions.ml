open Support

(* Streams written by released versions of liquidsoap, with two or more titles. The
   outside decoder says how much audio they hold. *)
let files =
  [("vorbis", "vorbis.ogg"); ("opus", "opus.ogg"); ("flac", "flac.ogg")]

let () =
  let directory = Sys.argv.(1) in
  List.iter
    (fun version ->
      List.iter
        (fun (name, file) ->
          let data =
            Reference.read_file
              (List.fold_left Filename.concat directory [version; file])
          in
          let pages = Pages.walk data in
          let links = List.filter Pages.bos pages in
          Check.that (List.length links >= 2) "%s, %s: links" version file;
          let played = Subject.decode Subject.vorbis data in
          Check.equal_int ~expected:(List.length links)
            (List.length played.links) "%s, %s: links played" version file;
          let titles =
            List.concat_map
              (fun (link : Subject.link) ->
                Check.that (link.codec = name) "%s, %s: codec" version file;
                List.filter_map
                  (fun (key, value) ->
                    if String.lowercase_ascii key = "title" then Some value
                    else None)
                  link.comments)
              played.links
          in
          Check.that
            (titles = ["one"; "two"; "three"])
            "%s, %s: titles %s" version file
            (String.concat ", " titles);
          Check.that
            (List.for_all
               (function `Gap _ | `Skipped -> false | _ -> true)
               played.summary)
            "%s, %s: %s" version file
            (Subject.describe played.summary);
          let samples =
            List.fold_left
              (fun sum audio -> sum + Signal.length audio)
              0 played.audio
          in
          let starts =
            List.map (fun (page : Pages.t) -> page.offset) links
            @ [String.length data]
          in
          let rec expected = function
            | start :: (stop :: _ as rest) ->
                let link = String.sub data start (stop - start) in
                (* ffmpeg refuses an Opus link that only has its headers. *)
                let empty =
                  name = "opus"
                  && List.length (Pages.packets (Pages.walk link)) = 2
                in
                (if empty then 0
                 else Reference.length ~codec:name ~channels:2 link)
                + expected rest
            | _ -> 0
          in
          Check.equal_int ~expected:(expected starts) samples "%s, %s: samples"
            version file;
          Check.that
            (List.for_all
               (fun audio -> Signal.level audio.(0) > 0.01)
               played.audio)
            "%s, %s: sound" version file;
          let reader = Subject.vorbis.open_reader data in
          let duration = Option.get (reader.duration ()) in
          let rate = if name = "opus" then 48000. else 44100. in
          Check.equal_int ~expected:samples
            (Float.to_int (Float.round (duration *. rate)))
            "%s, %s: duration" version file;
          let reached = reader.seek (duration /. 2.) in
          Check.that
            (Float.abs (reached -. (duration /. 2.)) < 1e-4)
            "%s, %s: seek" version file)
        files)
    (Array.to_list (Sys.readdir directory) |> List.sort compare);
  Check.finish ()
