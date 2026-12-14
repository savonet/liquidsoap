let contains ~sub s =
  let n = String.length sub in
  let rec at i =
    i + n <= String.length s && (String.sub s i n = sub || at (i + 1))
  in
  at 0

let refused ~from url =
  match Liqcurl.check_redirect ~pos:[] ~redirects:0 ~from url with
    | () -> false
    | exception Runtime_error.Runtime_error { msg = message; _ } ->
        if
          not
            (contains ~sub:"settings.http.allow_insecure_https_redirect" message)
        then failwith ("refusal does not name the setting: " ^ message);
        true

let () =
  assert (refused ~from:"https://a.example/x" "http://b.example/y");
  assert (refused ~from:"HTTPS://a.example/x" "http://a.example/x");
  assert (not (refused ~from:"https://a.example/x" "https://b.example/y"));
  assert (not (refused ~from:"http://a.example/x" "http://b.example/y"));
  Liqcurl.conf_allow_insecure_https_redirect#set true;
  assert (not (refused ~from:"https://a.example/x" "http://b.example/y"));
  print_endline "http_redirect_downgrade_test: 5 checks passed"
