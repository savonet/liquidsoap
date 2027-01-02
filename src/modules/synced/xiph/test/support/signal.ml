(** Samples, one array per channel. *)

let make channels length f =
  Array.init channels (fun channel -> Array.init length (f channel))

let silence channels length = make channels length (fun _ _ -> 0.)

(* One frequency per channel, so that each can be told from the others. *)
let frequency channel = 300. *. float (channel + 1)

let tone ?(rate = 48000) ?(level = 0.5) ?(frequency = frequency) channels length
    =
  make channels length (fun channel index ->
      level
      *. sin (2. *. Float.pi *. frequency channel *. float index /. float rate))

let noise ?(seed = 1) ?(level = 0.5) channels length =
  let state = Random.State.make [| seed |] in
  make channels length (fun _ _ -> level *. (Random.State.float state 2. -. 1.))

let impulse channels length position =
  make channels length (fun _ index -> if index = position then 0.9 else 0.)

let length samples = if samples = [||] then 0 else Array.length samples.(0)

let sub samples first count =
  Array.map (fun channel -> Array.sub channel first count) samples

let concat channels parts =
  if parts = [] then Array.make channels [||]
  else
    Array.init channels (fun channel ->
        Array.concat (List.map (fun part -> part.(channel)) parts))

let level channel =
  sqrt
    (Array.fold_left (fun sum x -> sum +. (x *. x)) 0. channel
    /. float (max 1 (Array.length channel)))

(** Largest difference, or infinity when the shapes differ. *)
let distance a b =
  if Array.map Array.length a <> Array.map Array.length b then infinity
  else (
    let largest = ref 0. in
    Array.iteri
      (fun channel ->
        Array.iteri (fun index x ->
            largest := Float.max !largest (Float.abs (x -. b.(channel).(index)))))
      a;
    !largest)

let peak channel =
  let best = ref 0 in
  Array.iteri
    (fun index x ->
      if Float.abs x > Float.abs channel.(!best) then best := index)
    channel;
  !best

(** Energy at a frequency, by Goertzel's algorithm. *)
let energy ~rate channel frequency =
  let c = 2. *. cos (2. *. Float.pi *. frequency /. float rate) in
  let a, b =
    Array.fold_left (fun (a, b) x -> ((c *. a) -. b +. x, a)) (0., 0.) channel
  in
  (a *. a) +. (b *. b) -. (c *. a *. b)
