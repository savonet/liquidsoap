type candidate = { offset : int; header : string }

(* [candidates] are newest first. [header] is the one of the newest stream
   start, for the access points that follow it; [None] before the writer's
   first stream start. *)
type t = { candidates : candidate list; header : string option }

(* [restart] is a stream start's offset with its header. *)
type chunk = { restart : (int * string) option; access_points : int list }

let empty = { candidates = []; header = None }

let chunk (encoder : Encoder.encoder) data =
  {
    restart =
      Option.map
        (fun offset -> (offset, Strings.to_string (encoder.header ())))
        (encoder.restart_offset ());
    access_points =
      (match encoder.access_points with
        | Some access_points -> access_points ()
        | None -> if Strings.is_empty data then [] else [0]);
  }

let append t ~tail { restart; access_points } =
  let stream_header = Option.map snd restart in
  let restart = Option.map fst restart in
  let points =
    List.sort_uniq Int.compare
      (Option.to_list restart
      @ List.filter (fun point -> Some point <> restart) access_points)
  in
  List.fold_left
    (fun t point ->
      if Some point = restart then
        {
          candidates = { offset = tail + point; header = "" } :: t.candidates;
          header = stream_header;
        }
      else (
        match t.header with
          | Some header ->
              {
                t with
                candidates = { offset = tail + point; header } :: t.candidates;
              }
          | None -> t))
    t points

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
