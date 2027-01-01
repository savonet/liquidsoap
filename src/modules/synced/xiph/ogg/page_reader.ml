type t = {
  window : Input.window;
  limit : int;
  mutable torn : bool;
  mutable started : bool;
}

let create ?(limit = max_int) source =
  { window = Input.window source; limit; torn = false; started = false }

let goto t offset =
  Input.goto t.window offset;
  t.torn <- false

let offset t = Input.offset t.window

let skip t length =
  if length > 0 then (
    Input.drop t.window length;
    t.torn <- true)

let is_capture window at =
  let rec check index =
    index = 4
    || Input.get window (at + index) = Char.code Page.capture.[index]
       && check (index + 1)
  in
  check 1

(* What is known of the bytes at a place where a page could start. *)
let candidate window at =
  let held = Input.available window - at in
  if held < Page.fixed_header then `Short
  else if (not (is_capture window at)) || Input.get window (at + 4) <> 0 then
    `No
  else (
    let count = Input.get window (at + 26) in
    let header = Page.fixed_header + count in
    if held < header then `Short
    else (
      let segments = Input.sub window (at + Page.fixed_header) count in
      let size = header + Page.body_length segments in
      if held < size then `Short
      else (
        let data = Input.sub window at size in
        if Page.has_valid_checksum data then `Page data else `No)))

(* First place, from [at], where a page is whole or could still become so. *)
let rec search window at =
  if at >= Input.available window then `Nothing
  else (
    match Input.index window at 'O' with
      | None -> `Nothing
      | Some at -> (
          match candidate window at with
            | `No -> search window (at + 1)
            | `Short -> `Short at
            | `Page data -> `Page (at, data)))

(* Once the input has ended, what looked like the start of a page hides the
   pages after it. *)
let rec search_rest window at =
  match search window at with
    | `Short at -> search_rest window (at + 1)
    | (`Nothing | `Page _) as result -> result

exception Limit

let next t =
  let limited offset = (not t.started) && offset >= t.limit in
  let take at data =
    if limited (offset t + at) then raise Limit;
    skip t at;
    t.started <- true;
    let page = Page.parse ~offset:(offset t) data in
    Input.drop t.window (String.length data);
    let torn = t.torn in
    t.torn <- false;
    Some (page, torn)
  in
  let rec next () =
    match search t.window 0 with
      | `Page (at, data) -> take at data
      | (`Short _ | `Nothing) as result ->
          skip t
            (match result with
              | `Short at -> at
              | `Nothing -> Input.available t.window);
          if limited (offset t) then raise Limit;
          if Input.fill t.window then next ()
          else (
            match search_rest t.window 0 with
              | `Page (at, data) -> take at data
              | `Nothing -> None)
  in
  next ()

let torn t = t.torn
let started t = t.started
