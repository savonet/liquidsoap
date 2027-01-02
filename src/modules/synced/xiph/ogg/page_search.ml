let rec next pages ~before accept =
  match Page_reader.next pages with
    | Some (page, _) when page.offset < before ->
        if accept page then Some page else next pages ~before accept
    | _ -> None

let first pages ~from ~before accept =
  Page_reader.goto pages from;
  next pages ~before accept

let collect pages ~from ~before accept =
  Page_reader.goto pages from;
  let rec collect last =
    match next pages ~before accept with
      | None -> last
      | Some page ->
          collect (page :: (match last with [] -> [] | page :: _ -> [page]))
  in
  collect []

let last_two pages ~from ~before accept =
  let rec search size =
    let start = max from (before - size) in
    match collect pages ~from:start ~before accept with
      | ([] | [_]) when start > from -> search (4 * size)
      | found -> found
  in
  search Page.max_size

let last pages ~from ~before accept =
  let rec search size =
    let start = max from (before - size) in
    match collect pages ~from:start ~before accept with
      | [] when start > from -> search (4 * size)
      | found -> List.nth_opt found 0
  in
  search Page.max_size

let rec narrow pages ~low ~high accept below =
  if high - low <= Page.max_size then low
  else (
    let middle = low + ((high - low) / 2) in
    match first pages ~from:middle ~before:high accept with
      | Some page when below page ->
          narrow pages ~low:page.offset ~high accept below
      | _ -> narrow pages ~low ~high:middle accept below)

let last_below pages ~from ~before accept below =
  let low = narrow pages ~low:from ~high:before accept below in
  Page_reader.goto pages low;
  let rec scan last =
    match next pages ~before accept with
      | Some page when below page -> scan (Some page)
      | _ -> last
  in
  scan None

let first_outside pages ~from ~before inside =
  let accept _ = true in
  let low = narrow pages ~low:from ~high:before accept inside in
  first pages ~from:low ~before (fun page -> not (inside page))
