%include "../test.liq"

# A request whose line and headers exceed settings.harbor.max_header_size is
# answered 431 and closed, without waiting for the rest of it. A source client
# with large headers under the limit still connects.
settings.harbor.max_header_size := 4096
port = 18293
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

def padded(prefix, size) =
  prefix ^ string.make(char_code=97, size - string.length(prefix))
end

def run() =
  # The server may close with part of the request unread, which resets the
  # connection and can drop its 431.
  oversized =
    exchange(
      padded(
        "GET / HTTP/1.0\r\nX-Big: ",
        4096 + 512
      )
    )
  check(
    "an oversized request head is refused at once: #{oversized}",
    null.defined(oversized)
    and (
      string.contains(
        prefix="HTTP/1.0 431",
        null.get(oversized).data
      )
      or (null.get(oversized).closed and null.get(oversized).data == "")
    )
  )
  description = string.make(char_code=98, 2000)
  reply =
    exchange(
      "SOURCE /live HTTP/1.0\r\nAuthorization: Basic #{
        string.base64.encode("source:pw")
      }\r\nContent-Type: audio/mpeg\r\nIce-Description: #{description}\r\n\r\n"
    )
  check(
    "a source client with large headers still connects: #{reply}",
    null.defined(reply)
    and string.contains(
      prefix="HTTP/1.0 200",
      null.get(reply).data
    )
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
