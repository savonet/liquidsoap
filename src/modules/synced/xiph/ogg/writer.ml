type running = {
  encode : float array array -> int -> int -> string;
  finish : unit -> string * (int * string) option;
  close : unit -> unit;
}

type encoder = {
  channels : int;
  start : serial:int -> Pager.parameters -> Comments.t -> string * running;
}

type output = {
  data : string;
  link_start : int option;
  rewrite : (int64 * string) option;
}

type link = { start : int64; header : string; running : running }

type t = {
  guard : Contract.guard;
  encoder : encoder;
  parameters : Pager.parameters;
  mutable serial : int;
  mutable written : int64;
  mutable pending : Comments.t option;
  mutable link : link option;
}

let nothing = { data = ""; link_start = None; rewrite = None }

let random_serial () =
  Int32.to_int (Random.State.bits32 (Random.State.make_self_init ()))
  land 0xffffffff

let create ?(page_size = 4096) ?(page_duration = 1.) encoder =
  {
    guard = Contract.guard ();
    encoder;
    parameters = Pager.parameters ~page_size ~page_duration;
    serial = random_serial ();
    written = 0L;
    pending = None;
    link = None;
  }

let run t f =
  Contract.run t.guard (fun () ->
      if t.guard.state = `Finished then invalid_arg "writer already finished";
      f ())

let start_link t comments =
  run t (fun () ->
      Comments.check comments;
      t.pending <- Some comments)

let count_output t output =
  t.written <- Int64.add t.written (Int64.of_int (String.length output.data));
  output

let close_link t =
  match t.link with
    | None -> nothing
    | Some { start; running; _ } ->
        let data, rewrite = running.finish () in
        running.close ();
        t.link <- None;
        let rewrite =
          Option.map
            (fun (position, data) ->
              (Int64.add start (Int64.of_int position), data))
            rewrite
        in
        count_output t { nothing with data; rewrite }

let open_link t =
  let comments = Option.value ~default:[] t.pending in
  let header, running =
    t.encoder.start ~serial:t.serial t.parameters comments
  in
  t.link <- Some { start = t.written; header; running };
  t.pending <- None;
  t.serial <- (t.serial + 1) land 0xffffffff;
  (count_output t { nothing with data = header }, running)

let append t output data =
  ignore (count_output t { nothing with data });
  { output with data = output.data ^ data }

let encode t samples offset length =
  run t (fun () ->
      Contract.check_samples ~channels:t.encoder.channels samples offset length;
      if length = 0 then nothing
      else
        Contract.codec t.guard (fun () ->
            match t.link with
              | Some { running; _ } when t.pending = None ->
                  append t nothing (running.encode samples offset length)
              | _ ->
                  let last = close_link t in
                  let first, running = open_link t in
                  let output =
                    {
                      last with
                      data = last.data ^ first.data;
                      link_start = Some (String.length last.data);
                    }
                  in
                  append t output (running.encode samples offset length)))

let finish t =
  Contract.run t.guard (fun () ->
      if t.guard.state = `Finished then nothing
      else (
        let output = Contract.codec t.guard (fun () -> close_link t) in
        t.guard.state <- `Finished;
        output))

let header t =
  Contract.run t.guard (fun () ->
      match t.link with None -> "" | Some { header; _ } -> header)

let close t =
  Contract.close t.guard (fun () ->
      Option.iter (fun { running; _ } -> running.close ()) t.link;
      t.link <- None)
