type candidate = { offset : int; header : Strings.t }

(* [header] is the current stream's, [None] before the writer's first stream
   start, whose access points have no known header. *)
type t = { candidates : candidate list; header : Strings.t option }

type chunk = {
  restart : int option;
  access_points : int list;
  header : Strings.t;
}

let empty = { candidates = []; header = None }

(* The header bytes come before the access points that follow them, so the
   header read with a chunk holding access points is complete. *)
let chunk (encoder : Encoder.encoder) data =
  {
    restart = encoder.restart_offset ();
    access_points =
      (match encoder.access_points with
        | Some access_points -> access_points ()
        | None -> if Strings.is_empty data then [] else [0]);
    header = encoder.header ();
  }

(* Access points before a stream start in the same chunk belong to the
   previous stream, whose header the records already hold. *)
let append t ~tail { restart; access_points; header } =
  let points =
    List.sort_uniq Int.compare (Option.to_list restart @ access_points)
  in
  let add (t : t) offset header =
    { t with candidates = { offset = tail + offset; header } :: t.candidates }
  in
  let t =
    List.fold_left
      (fun (t : t) point ->
        match (restart, t.header) with
          | Some start, _ when point = start ->
              { (add t point Strings.empty) with header = Some header }
          | Some start, Some previous when point < start -> add t point previous
          | _, Some _ -> add t point header
          | _, None -> t)
      t points
  in
  match (t : t).header with
    | Some _ -> { t with header = Some header }
    | None -> t

let prune t ~window =
  {
    t with
    candidates =
      List.filter (fun { offset; _ } -> offset >= window) t.candidates;
  }

let newest t =
  match t.candidates with { offset; _ } :: _ -> Some offset | [] -> None

let first_from t from =
  List.fold_left
    (fun first candidate ->
      if candidate.offset >= from then Some candidate else first)
    None t.candidates

let choose t ~tail ~window ~history =
  let in_window =
    List.filter
      (fun { offset; _ } -> offset >= window && offset <= tail)
      t.candidates
  in
  match
    List.find_opt (fun { offset; _ } -> offset <= tail - history) in_window
  with
    | Some candidate -> Some candidate
    | None -> List.fold_left (fun _ candidate -> Some candidate) None in_window
