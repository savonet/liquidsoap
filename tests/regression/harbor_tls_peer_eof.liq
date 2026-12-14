%include "../test.liq"

# A client that completes its TLS handshake, starts a request and closes its
# TCP connection without a close_notify frees its connection at once, with
# either TLS transport: with one connection per port, a second client is then
# answered well before settings.harbor.header_timeout.
settings.harbor.max_connections := 1
settings.harbor.header_timeout := 60.
max_wait = 15.
checks = ref(0)

transports =
  [
    (
      "ssl",
      18315,
      http.transport.ssl(
        certificate="../streams/ssl.cert",
        key="../streams/ssl.key"
      )
    ),
    (
      "tls",
      18317,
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

# `-quiet` keeps `openssl s_client` connected past the end of its input, until
# it is killed, which closes the socket without a close_notify.
def abandoned_request(port) =
  ignore(
    process.run(
      timeout=30.,
      "printf 'GET /ping HTTP/1.0\\r\\n' | timeout -s KILL 3 openssl s_client \
       -quiet -connect 127.0.0.1:#{port} 2>/dev/null"
    )
  )
end

def fetch(port) =
  process.read(
    "curl -sk -m 5 " ^
      process.quote("https://127.0.0.1:#{port}/ping")
  )
end

# Seconds until a client is answered, or null after `max_wait` seconds.
def answered_after(port) =
  start = time()
  answered = ref(null)
  while not null.defined(answered()) and time() - start < max_wait do
    if fetch(port) == "pong" then answered := time() - start end
    if not null.defined(answered()) then thread.pause(0.5) end

  end
  answered()
end

def run() =
  list.iter(
    fun (t) ->
      begin
        let (name, port, _) = t
        abandoned_request(port)
        answered = answered_after(port)
        check(
          "#{name}: a client is answered after another closed its TLS connection \
           mid-request: #{answered}",
          null.defined(answered)
        )
      end,
    transports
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
