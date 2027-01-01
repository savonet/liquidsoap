type output = { data : string; rewrite : (int * string) option }

type t = {
  guard : Contract.guard;
  encoder : Codec.encoder;
  channels : int;
  header : string;
  mutable started : bool;
}

let nothing = { data = ""; rewrite = None }

let create ?(comments = []) ?picture config =
  Comments.check comments;
  let encoder = Codec.create_encoder ~comments ?picture config in
  {
    guard = Contract.guard ();
    encoder;
    channels = config.channels;
    header = Codec.take_output encoder;
    started = false;
  }

let with_header t data =
  if t.started then data
  else (
    t.started <- true;
    t.header ^ data)

let encode t samples offset length =
  Contract.run t.guard (fun () ->
      if t.guard.state = `Finished then invalid_arg "encoder already finished";
      Contract.check_samples ~channels:t.channels samples offset length;
      if length = 0 then nothing
      else
        Contract.codec t.guard (fun () ->
            Codec.encode t.encoder samples offset length;
            {
              data = with_header t (Codec.take_output t.encoder);
              rewrite = None;
            }))

let stream_info_position =
  String.length Metadata.marker + Metadata.header_length

let finish t =
  Contract.run t.guard (fun () ->
      if t.guard.state = `Finished || not t.started then (
        t.guard.state <- `Finished;
        nothing)
      else
        Contract.codec t.guard (fun () ->
            let stream_info = Codec.finish t.encoder in
            let data = Codec.take_output t.encoder in
            t.guard.state <- `Finished;
            { data; rewrite = Some (stream_info_position, stream_info) }))

let header t = Contract.run t.guard (fun () -> t.header)
let close t = Contract.close t.guard (fun () -> Codec.close_encoder t.encoder)
