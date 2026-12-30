%include "../test.liq"

# The ICY and Range headers input.http sends. The server refuses every request:
# only the headers matter.
port = 18203

requests = ref([])

harbor.http.register(
  port=port,
  method="GET",
  "/:name",
  fun (request, response) ->
    begin
      asked =
        (
          list.assoc.mem("icy-metadata", request.headers),
          list.assoc.mem("range", request.headers)
        )
      atomic(fun () -> requests := [...requests(), (request.path, asked)])
      response.status_code(404)
    end
)

def url(name) =
  "http://127.0.0.1:#{port}/#{name}"
end

def connect(s) =
  output.dummy(fallible=true, s)
end

connect(input.http(poll_delay=0.2, url("default")))
connect(input.http(poll_delay=0.2, icy_metadata=false, url("no_icy")))
connect(input.http(poll_delay=0.2, seekable=true, url("seekable")))

# (name, (ICY metadata requested, range requested))
expected =
  [
    ("default", (true, false)),
    ("no_icy", (false, false)),
    ("seekable", (true, true))
  ]

def received((name, _)) =
  list.assoc.mem("/#{name}", requests())
end

def check((name, headers)) =
  if
    not received((name, headers))
  then
    test.fail(
      "#{name}: no request received"
    )
  end
  got = list.assoc("/#{name}", requests())
  if
    got != headers
  then
    test.fail(
      "#{name}: (icy, range) is #{got}, expected #{headers}"
    )
  end
end

def f() =
  deadline = time() + 30.
  while not list.for_all(received, expected) and time() < deadline do
    thread.pause(0.1)

  end
  list.iter(check, expected)
  test.pass()
end

test.check(f)
