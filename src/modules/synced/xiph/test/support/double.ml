(** An input over a string, with faults on demand. *)

exception Fault of int

type t = {
  data : string;
  mutable position : int;
  mutable calls : int;
  mutable bytes_read : int;
  mutable reads_after_end : int;
}

(** [chunk] is the most a read returns. [hook] is called with the number of each
    call of any of the functions, before it does anything. *)
let make ?(chunk = max_int) ?(seekable = true) ?(hook = ignore) data =
  let t =
    { data; position = 0; calls = 0; bytes_read = 0; reads_after_end = 0 }
  in
  let called () =
    t.calls <- t.calls + 1;
    hook t.calls
  in
  let read buffer offset length =
    called ();
    let count =
      min (min chunk length) (max 0 (String.length data - t.position))
    in
    if count = 0 then t.reads_after_end <- t.reads_after_end + 1;
    Bytes.blit_string data
      (min t.position (String.length data))
      buffer offset count;
    t.position <- t.position + count;
    t.bytes_read <- t.bytes_read + count;
    count
  in
  let seek position =
    called ();
    t.position <- position
  in
  let length () =
    called ();
    String.length data
  in
  (t, read, if seekable then Some (seek, length) else None)

let ogg ?chunk ?seekable ?hook data =
  let t, read, seekable = make ?chunk ?seekable ?hook data in
  ( t,
    {
      Ogg.read;
      seekable =
        Option.map (fun (seek, length) -> { Ogg.seek; length }) seekable;
    } )

let flac ?chunk ?seekable ?hook data =
  let t, read, seekable = make ?chunk ?seekable ?hook data in
  ( t,
    {
      Flac.read;
      seekable =
        Option.map (fun (seek, length) -> { Flac.seek; length }) seekable;
    } )
