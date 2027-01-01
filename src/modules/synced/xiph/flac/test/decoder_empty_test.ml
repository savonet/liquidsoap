(* A stream that ends before its header is not flac. *)

let () =
  match Flac.Decoder.create ~read:(fun _ _ _ -> 0) ~write:ignore () with
    | _ -> failwith "Created a decoder from an empty stream"
    | exception Flac.Decoder.Not_flac -> ()
