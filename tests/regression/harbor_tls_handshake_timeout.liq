%include "../test.liq"

# A client trickling its TLS handshake neither stalls the port, nor keeps its
# connection past settings.harbor.header_timeout, with either TLS transport.
settings.harbor.header_timeout := 3.
max_wait = 20.
checks = ref(0)

transports =
  [
    (
      "ssl",
      18311,
      http.transport.ssl(
        certificate="../streams/ssl.cert",
        key="../streams/ssl.key"
      )
    ),
    (
      "tls",
      18313,
      http.transport.tls(
        certificate="../streams/ssl.cert",
        key="../streams/ssl.key"
      )
    )
  ]

list.iter(
  fun (t) ->
    begin
      let (_, port, transport) = t
      harbor.http.register.simple(
        port=port,
        transport=transport,
        method="GET",
        "/ping",
        fun (_) -> http.response(data="pong")
      )
    end,
  transports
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

def fetch(port) =
  process.read(
    "curl -sk -m 10 " ^
      process.quote("https://127.0.0.1:#{port}/ping")
  )
end

# The reply of a client fetching while another sends a 16kB handshake record a
# byte at a time, and when the server closed the latter (null: after `max_wait`).
def stuck_and_fetched(port) =
  sock = connect(port)
  try
    sock.write("\x16\x03\x01\x40\x00")

    # Lets the accept task take the stuck client first: without it the check may
    # miss a stall, but never fails wrongly.
    thread.pause(0.5)
    reply = ref(null)
    thread.run(fun () -> reply := fetch(port))
    start = time()
    closed = ref(null)
    while not null.defined(closed()) and time() - start < max_wait do
      try
        sock.write(timeout=1., "a")
      catch _ do
        closed := time() - start
      end
      if is_closed(sock) then closed := time() - start end

    end
    while not null.defined(reply()) and time() - start < max_wait do
      thread.pause(0.1)

    end
    (
      reply()
        ?? "<no reply>",
      closed()
    )
  finally
    sock.close()
  end
end

def run() =
  list.iter(
    fun (t) ->
      begin
        let (name, port, _) = t
        let (reply, closed) = stuck_and_fetched(port)
        check(
          "#{name}: a client gets an answer while another trickles its \
           handshake: #{string.quote(reply)}",
          reply == "pong"
        )
        check(
          "#{name}: the trickling client is closed by the deadline: #{closed}",
          null.defined(closed)
        )
      end,
    transports
  )
  if
    checks() != 4
  then
    test.fail(
      "only #{checks()} checks ran"
    )
  end
  test.pass()
end

thread.run(delay=1., run)
