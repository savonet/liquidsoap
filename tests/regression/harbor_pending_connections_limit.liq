%include "../test.liq"

# settings.harbor.max_connections caps the connections of a port whose request
# is still being read: past it, a new connection is closed at once. Closing
# the pending ones frees their slots, and a source client connects again.
settings.harbor.max_connections := 2
port = 18297
checks = ref(0)

live = input.harbor(port=port, password="pw", "live")
output.dummy(fallible=true, live)

def check(label, cond) =
  checks := checks() + 1
  if not cond then test.fail(label) end
end

def connect() =
  sock = socket.unix()
  sock.connect(
    socket.address.internet_address(socket.internet_address("127.0.0.1"), port)
  )
  sock
end

# What the server sends after `request`, up to the end of its reply head, and
# whether it closed the connection; null if it stayed silent for 5s.
def exchange(request) =
  sock = connect()
  data = ref("")
  closed = ref(false)
  silent = ref(false)
  try
    sock.write(request)
    def rec read() =
      try
        chunk = sock.read(timeout=5.)
        if chunk == "" then closed := true end
        data := data() ^ chunk
      catch err do
        if
          string.contains(substring="Timeout", err.message)
        then
          silent := true
        else
          closed := true
        end
      end
      if
        not closed()
        and not silent()
        and not string.contains(substring="\r\n\r\n", data())
      then
        read()
      end
    end

    read()
  finally
    sock.close()
  end
  silent() and data() == "" ? null : {data = data(), closed = closed()}
end

def source_request() =
  exchange(
    "SOURCE /live HTTP/1.0\r\nAuthorization: Basic #{
      string.base64.encode("source:pw")
    }\r\nContent-Type: audio/mpeg\r\n\r\n"
  )
end

# Retries a source request until it is admitted, for at most 10s.
def source_admitted() =
  start = time()
  def rec attempt() =
    reply = source_request()
    if
      null.defined(reply)
      and string.contains(
        prefix="HTTP/1.0 200",
        null.get(reply).data
      )
    then
      true
    elsif
      time() - start < 10.
    then
      thread.pause(0.2)
      attempt()
    else
      false
    end
  end

  attempt()
end

def run() =
  # Connections are accepted in the order they were made.
  pending = [connect(), connect()]
  try
    list.iter(
      fun (sock) ->
        sock.write(
          "GET / HTTP/1.0\r\n"
        ),
      pending
    )
    third =
      exchange(
        "GET / HTTP/1.0\r\n"
      )
    check(
      "a connection past the cap is closed at once: #{third}",
      null.defined(third)
      and null.get(third).closed
      and null.get(third).data == ""
    )
  finally
    list.iter(fun (sock) -> sock.close(), pending)
  end
  check(
    "a source client connects once the pending connections are gone",
    source_admitted()
  )
  if
    checks() != 2
  then
    test.fail(
      "only #{checks()} checks ran"
    )
  end
  test.pass()
end

thread.run(delay=1., run)
