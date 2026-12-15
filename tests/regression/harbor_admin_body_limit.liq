%include "../test.liq"

# An `/admin` request announcing a body larger than
# settings.harbor.max_admin_body_size is answered 413 at once, before
# authentication and without reading the body. A metadata update under the
# limit still goes through.
settings.harbor.max_admin_body_size := 1024
port = 18295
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

def reply_head(reply) =
  null.defined(reply)
    ? null.get(reply).data
    : "no reply"
end

def credentials() =
  "Authorization: Basic #{string.base64.encode("source:pw")}\r\n"
end

def run() =
  oversized =
    exchange(
      "POST /admin/metadata?mode=updinfo&mount=/live HTTP/1.0\r\nContent-Length: \
       100000\r\n\r\n"
    )
  check(
    "an oversized admin body is 413: #{reply_head(oversized)}",
    string.contains(
      prefix="HTTP/1.0 413",
      reply_head(oversized)
    )
  )
  source = connect()
  try
    source.write(
      "SOURCE /live HTTP/1.0\r\n#{credentials()}Content-Type: audio/mpeg\r\n\r\n"
    )
    connected = source.read(timeout=5.)
    check(
      "the source connects: #{connected}",
      string.contains(
        prefix="HTTP/1.0 200",
        connected
      )
    )
    body = "song=hello"
    update =
      exchange(
        "POST /admin/metadata?mode=updinfo&mount=/live HTTP/1.0\r\n#{
          credentials()
        }Content-Type: application/x-www-form-urlencoded\r\nContent-Length: #{
          string.length(body)
        }\r\n\r\n#{body}"
      )
    check(
      "a metadata update under the limit goes through: #{reply_head(update)}",
      string.contains(
        prefix="HTTP/1.0 200",
        reply_head(update)
      )
    )
  finally
    source.close()
  end
  if
    checks() != 3
  then
    test.fail(
      "only #{checks()} checks ran"
    )
  end
  test.pass()
end

thread.run(delay=1., run)
