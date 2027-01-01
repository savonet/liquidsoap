type seekable = { seek : int -> unit; length : unit -> int }
type t = { read : bytes -> int -> int -> int; seekable : seekable option }

exception Not_seekable

let () =
  Printexc.register_printer (function
    | Not_seekable -> Some "Input cannot seek"
    | _ -> None)

type source = { input : t; mutable at : int option }

let source input = { input; at = Some 0 }
let can_seek source = source.input.seekable <> None

let length source =
  match source.input.seekable with
    | None -> raise Not_seekable
    | Some { length } ->
        let length = length () in
        if length < 0 then invalid_arg "input of a negative length";
        length

let chunk = 8192

type window = {
  source : source;
  mutable bytes : bytes;
  mutable first : int;
  mutable count : int;
  mutable offset : int;
  mutable ended : bool;
}

let window source =
  {
    source;
    bytes = Bytes.create (2 * chunk);
    first = 0;
    count = 0;
    offset = 0;
    ended = false;
  }

let available window = window.count
let offset window = window.offset
let get window index = Bytes.get_uint8 window.bytes (window.first + index)
let peek window f = f window.bytes window.first window.count

let sub window index length =
  Bytes.sub_string window.bytes (window.first + index) length

let index window index char =
  match Bytes.index_from_opt window.bytes (window.first + index) char with
    | Some position when position < window.first + window.count ->
        Some (position - window.first)
    | _ -> None

let drop window length =
  window.first <- window.first + length;
  window.count <- window.count - length;
  window.offset <- window.offset + length

let goto window offset =
  window.first <- 0;
  window.count <- 0;
  window.offset <- offset;
  window.ended <- false

let make_room window =
  let capacity = Bytes.length window.bytes in
  if window.first + window.count + chunk > capacity then (
    let bytes =
      if window.count + chunk > capacity then
        Bytes.create ((2 * window.count) + chunk)
      else window.bytes
    in
    Bytes.blit window.bytes window.first bytes 0 window.count;
    window.bytes <- bytes;
    window.first <- 0)

(* Two windows share a source, so each puts the input back where it needs it. *)
let align window =
  let { input; at } = window.source in
  let wanted = window.offset + window.count in
  match input.seekable with
    | Some { seek } when at <> Some wanted ->
        window.source.at <- None;
        seek wanted;
        window.source.at <- Some wanted
    | _ -> ()

let fill window =
  (not window.ended)
  && begin
    align window;
    make_room window;
    let read =
      window.source.input.read window.bytes (window.first + window.count) chunk
    in
    if read < 0 || chunk < read then
      invalid_arg "input returned a length out of range";
    window.source.at <- Option.map (( + ) read) window.source.at;
    window.count <- window.count + read;
    window.ended <- read = 0;
    read > 0
  end

let rec ensure window length =
  window.count >= length || (fill window && ensure window length)
