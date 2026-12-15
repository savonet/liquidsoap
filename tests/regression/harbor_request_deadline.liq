%include "../test.liq"

# settings.harbor.header_timeout bounds the whole time a client has to send its
# request, not each wait: a client trickling its headers a byte at a time is
# closed once it has passed, and so is a websocket client that never sends its
# hello. A source client still connects afterwards.
settings.harbor.header_timeout := 3.
port = 18291
max_wait = 20.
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

# Whether the server has closed `sock`, waiting 0.2s for what it sends.
def is_closed(sock) =
  try
    sock.read(timeout=0.2) == ""
  catch err do
    not string.contains(substring="Timeout", err.message)
  end
end

# Seconds until the server closes `sock` while `step` keeps it busy, or null
# if it is still open after `max_wait` seconds.
def closed_after(sock, step) =
  start = time()
  closed = ref(null)
  while not null.defined(closed()) and time() - start < max_wait do
    try
      step()
    catch _ do
      closed := time() - start
    end
    if is_closed(sock) then closed := time() - start end

  end
  closed()
end

def trickled_headers() =
  sock = connect()
  try
    sock.write(
      "GET / HTTP/1.0\r\nX-Slow: "
    )
    closed_after(sock, fun () -> sock.write(timeout=1., "a"))
  finally
    sock.close()
  end
end

def silent_websocket() =
  sock = connect()
  try
    sock.write(
      "GET /live HTTP/1.1\r\nUpgrade: websocket\r\nConnection: \
       Upgrade\r\nSec-WebSocket-Key: \
       dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: \
       13\r\nSec-WebSocket-Protocol: webcast\r\n\r\n"
    )
    closed_after(sock, fun () -> ())
  finally
    sock.close()
  end
end

def source_reply() =
  sock = connect()
  try
    sock.write(
      "SOURCE /live HTTP/1.0\r\nAuthorization: Basic #{
        string.base64.encode("source:pw")
      }\r\nContent-Type: audio/mpeg\r\n\r\n"
    )
    sock.read(timeout=5.)
  finally
    sock.close()
  end
end

def run() =
  trickled = trickled_headers()
  check(
    "a client trickling its headers is closed by the deadline: #{trickled}",
    null.defined(trickled)
  )
  websocket = silent_websocket()
  check(
    "a websocket client without hello is closed by the deadline: #{websocket}",
    null.defined(websocket)
  )
  reply = source_reply()
  check(
    "a source client still connects: #{reply}",
    string.contains(
      prefix="HTTP/1.0 200",
      reply
    )
  )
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
