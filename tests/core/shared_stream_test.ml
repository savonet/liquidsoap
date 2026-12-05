(* A late reader's entry header is the whole header of the stream its start
   belongs to: also when the writer returns that header across two takes, and
   for a start before a new stream's in the same take. *)

let encoder ~header ~restart ~access_points =
  {
    Encoder.encode_metadata = (fun _ -> ());
    header = (fun () -> Strings.of_string header);
    encode = (fun _ -> Strings.empty);
    stop = (fun () -> Strings.empty);
    bitrate = (fun () -> None);
    access_points = Some (fun () -> access_points);
    restart_offset = (fun () -> restart);
  }

let append records ~tail ~header ~restart ~access_points data =
  Shared_stream.append records ~tail
    (Shared_stream.chunk
       (encoder ~header ~restart ~access_points)
       (Strings.of_string data))

let expect records ~from ~offset ~header =
  match Shared_stream.first_from records from with
    | Some candidate when candidate.Shared_stream.offset <> offset ->
        failwith
          (Printf.sprintf "candidate at %d, expected %d"
             candidate.Shared_stream.offset offset)
    | Some { Shared_stream.header = entry; _ } ->
        let entry = Strings.to_string entry in
        if entry <> header then
          failwith
            (Printf.sprintf "entry header at %d: %S, expected %S" offset entry
               header)
    | None -> failwith (Printf.sprintf "no candidate from %d" from)

let () =
  let records =
    append Shared_stream.empty ~tail:0 ~header:"HEA" ~restart:(Some 0)
      ~access_points:[] "HEA"
  in
  let records =
    append records ~tail:3 ~header:"HEADER" ~restart:None ~access_points:[3]
      "DERdata"
  in
  expect records ~from:1 ~offset:6 ~header:"HEADER";
  let records =
    append records ~tail:10 ~header:"NEXT" ~restart:(Some 4)
      ~access_points:[0; 8] "dataNEXTdata"
  in
  expect records ~from:10 ~offset:10 ~header:"HEADER";
  expect records ~from:11 ~offset:14 ~header:"";
  expect records ~from:15 ~offset:18 ~header:"NEXT"
