type t = { data : float array array; size : int; mutable filled : int }

let create ~channels size =
  { data = Array.init channels (fun _ -> Array.make size 0.); size; filled = 0 }

let filled t = t.filled
let data t = t.data

let add t samples offset length f =
  let rec add offset length =
    if length > 0 then (
      let count = min length (t.size - t.filled) in
      Array.iteri
        (fun channel data ->
          Array.blit samples.(channel) offset data t.filled count)
        t.data;
      t.filled <- t.filled + count;
      if t.filled = t.size then (
        f t.data;
        t.filled <- 0);
      add (offset + count) (length - count))
  in
  add offset length

let pad t =
  Array.iter
    (fun data -> Array.fill data t.filled (t.size - t.filled) 0.)
    t.data;
  t.filled <- 0
