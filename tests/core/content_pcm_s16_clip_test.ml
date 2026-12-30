(* Samples out of range are clipped, not wrapped around. *)

let samples ba = List.init (Bigarray.Array1.dim ba) (Bigarray.Array1.get ba)

let check name expected data =
  let got = samples data.(0) in
  if got <> expected then
    failwith
      (Printf.sprintf "%s: expected [%s], got [%s]" name
         (String.concat "; " (List.map string_of_int expected))
         (String.concat "; " (List.map string_of_int got)))

let audio = [| [| 0.; 0.5; 1.; 1.3; 3.; -1.; -1.3; -3. |] |]
let clipped = [0; 16383; 32767; 32767; 32767; -32767; -32768; -32768]
let () = check "from_audio" clipped (Content_pcm_s16.from_audio audio)

let () =
  let dst = Content_pcm_s16.from_audio [| Array.make 8 0. |] in
  Content_pcm_s16.blit_audio audio 0 dst 0 8;
  check "blit_audio" clipped dst

let () =
  let data =
    Content_pcm_s16.from_audio [| [| 0.; 0.25; 0.5; 1.; -0.5; -1. |] |]
  in
  Content_pcm_s16.amplify data 3.;
  check "amplify" [0; 24573; 32767; 32767; -32768; -32768] data
