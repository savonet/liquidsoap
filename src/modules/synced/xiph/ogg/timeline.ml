type clock = [ `Floating | `Lost | `Sure ]

type t = {
  drop_early : bool;
  mutable clock : clock;
  mutable next : int;
  mutable origin : int;
}

let create ~pre_skip ~drop_early =
  { drop_early; clock = `Floating; next = 0; origin = pre_skip }

let lose t = if t.clock = `Sure then t.clock <- `Lost

let join t ~origin =
  t.origin <- origin;
  t.clock <- `Lost

(* [next] counts from 0 until a position is known, which says by how much the
   count and the origin are off. *)
let settle t ~total ~eos granule =
  let shift = granule - t.next - total in
  if not (eos && shift < 0) then (
    if not (shift < 0 && t.drop_early) then t.origin <- t.origin + shift;
    t.next <- t.next + shift);
  t.clock <- `Sure

let start_page t ~total ~malformed ~eos granule =
  match granule with
    | None -> ()
    | Some granule -> (
        let start = granule - total in
        match t.clock with
          | `Floating -> settle t ~total ~eos granule
          | `Lost ->
              if (not eos) || start > t.next then t.next <- start;
              t.clock <- `Sure
          | `Sure -> if not (malformed || eos) then t.next <- start)

let end_page t ~eos granule =
  match granule with
    | Some granule when t.clock <> `Floating ->
        if (not eos) || (t.clock = `Lost && granule > t.next) then
          t.next <- granule;
        t.clock <- `Sure
    | _ -> ()
