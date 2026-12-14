%include "../test.liq"

# http.get redirects stay on http(s), are bounded, and do not carry
# credentials to another origin.
origin_port = 17471
other_port = 17472
token =
  "Bearer redirect-secret"
secret_file = file.temp("http_redirect", ".txt")
secret = "local-file-content-17471"
file.write(data=secret, secret_file)

def authorization(req) =
  header =
    list.find(
      default=("", "none"),
      fun (h) -> string.case(lower=true, fst(h)) == "authorization",
      req.headers
    )

  snd(header)
end

def echo_authorization(req, res) =
  res.data(authorization(req))
end

def redirect_to(location) =
  fun (_, res) -> res.redirect(status_code=302, location)
end

loop_hits = ref(0)

# Past any sane cap, stop redirecting so that a missing cap fails instead of
# hanging.
def loop(_, res) =
  hits =
    atomic(
      fun () ->
        begin
          loop_hits := loop_hits() + 1
          loop_hits()
        end
    )

  if
    hits < 50
  then
    res.redirect(status_code=302, "/loop")
  else
    res.data(
      "loop escaped"
    )
  end
end

harbor.http.register(port=other_port, "/record", echo_authorization)
harbor.http.register(port=origin_port, "/record", echo_authorization)
harbor.http.register(
  port=origin_port,
  "/cross",
  redirect_to("http://localhost:#{other_port}/record")
)
harbor.http.register(port=origin_port, "/same", redirect_to("/record"))
harbor.http.register(
  port=origin_port,
  "/file",
  redirect_to("file://#{secret_file}")
)
harbor.http.register(port=origin_port, "/loop", loop)
harbor.http.register(
  port=origin_port,
  "/ftp",
  redirect_to("ftp://user:refused-password@localhost/file")
)

def get(url) =
  http.get(headers=[("Authorization", token)], url)
end

# The stream variant sees body data delivered before an error is raised.
def check_refused(~userinfo="", route, ~leak, ~reason) =
  received = ref("")
  def on_body_data(data) =
    received := received() ^ (data ?? "")
  end

  error_message =
    try
      http.get.stream(
        headers=[("Authorization", token)],
        on_body_data=on_body_data,
        "http://#{userinfo}localhost:#{origin_port}#{route}"
      )
      null
    catch err : [error.http] do
      err.message
    end

  if
    string.contains(substring=leak, received())
  then
    test.fail(
      "redirect #{route} delivered refused content: #{received()}"
    )
  end
  if
    not string.contains(substring=reason, error_message ?? "")
  then
    test.fail(
      "redirect #{route} not refused with #{reason}: #{error_message}"
    )
  end
  if
    userinfo != ""
    and string.contains(substring="password", error_message ?? "")
  then
    test.fail(
      "redirect #{route} error shows URL credentials: #{error_message}"
    )
  end
end

# Harbor registers handlers in a start hook, which can still be running when
# the check starts.
def wait_for_handler(port) =
  deadline = time() + 10.
  def ready() =
    http.get(timeout=1., "http://localhost:#{port}/record").status_code == 200
  end

  while not ready() do
    if
      time() > deadline
    then
      test.fail(
        "harbor handler on port #{port} not ready"
      )
    end
    thread.pause(0.1)

  end
end

def check() =
  try
    wait_for_handler(origin_port)
    wait_for_handler(other_port)

    cross_answer = get("http://localhost:#{origin_port}/cross")
    if
      cross_answer.status_code != 200
    then
      test.fail(
        "cross-origin redirect: status #{cross_answer.status_code}"
      )
    end
    if
      cross_answer != "none"
    then
      test.fail(
        "cross-origin redirect forwarded Authorization: #{cross_answer}"
      )
    end

    same_answer = get("http://localhost:#{origin_port}/same")
    if
      same_answer != token
    then
      test.fail(
        "same-origin redirect dropped Authorization: #{same_answer}"
      )
    end

    # curl reads a URL without scheme as http.
    schemeless_answer = get("localhost:#{origin_port}/same")
    if
      schemeless_answer != token
    then
      test.fail(
        "same-origin redirect without scheme dropped Authorization: #{
          schemeless_answer
        }"
      )
    end

    check_refused(
      "/file",
      leak=secret,
      reason="only http and https"
    )
    check_refused(
      "/loop",
      leak="loop escaped",
      reason="Too many redirects"
    )
    if
      loop_hits() > 11
    then
      test.fail(
        "redirect loop followed #{loop_hits()} times"
      )
    end

    loop_hits := 0
    check_refused(
      userinfo="user:loop-password@",
      "/loop",
      leak="loop escaped",
      reason="Too many redirects"
    )
    check_refused(
      userinfo="user:origin-password@",
      "/ftp",
      leak="refused-password",
      reason="only http and https"
    )

    test.pass()
  finally
    file.remove(secret_file)
  end
end

test.check(check)
