%include "../test.liq"

# A stalled TLS handshake is closed at settings.harbor.header_timeout even
# while every threaded scheduler slot is held, here by this test's thread and
# a slow HTTP handler.
settings.harbor.header_timeout := 3.
settings.scheduler.blocking_tasks := 2
plain_port = 18333
tls_port = 18335
slow_for = 20.
max_wait = 15.
checks = ref(0)
slow_started = ref(false)
slow_done = ref(false)

def slow(_) =
  slow_started := true
  thread.pause(slow_for)
  slow_done := true
  http.response(data="slow")
end

harbor.http.register.simple(port=plain_port, method="GET", "/slow", slow)
harbor.http.register.simple(
  port=tls_port,
  transport=http.transport.ssl(
    certificate="../streams/ssl.cert",
    key="../streams/ssl.key"
  ),
  method="GET",
  "/ping",
  fun (_) -> http.response(data="pong")
)

def check(label, cond) =
  checks := checks() + 1
  if not cond then test.fail(label) end
end

def connect(port) =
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

def wait_until(pred) =
  start = time()
  while not pred() and time() - start < max_wait do thread.pause(0.1)  end
  pred()
end

def run() =
  busy = connect(plain_port)
  stuck = connect(tls_port)
  try
    busy.write(
      "GET /slow HTTP/1.0\r\n\r\n"
    )
    check(
      "the slow handler holds a threaded slot",
      wait_until({slow_started()})
    )
    stuck.write("\x16\x03\x01\x40\x00")
    closed = wait_until({is_closed(stuck)})
    check(
      "the stalled handshake is closed while the slow handler runs: closed #{
        closed
      }, slow handler done #{slow_done()}",
      closed and not slow_done()
    )
  finally
    busy.close()
    stuck.close()
  end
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
