%include "../test.liq"

# input.http refuses a server whose certificate it cannot verify for the host
# it names, whatever FFmpeg's own default: ca_file or tls_verify=0 let it in.
# Each refused input logs the hint naming them once, whatever its retries.
port = 18124
other_port = 18125

def serve(port, certificate, key) =
  output.harbor(
    port=port,
    transport=http.transport.ssl(certificate=certificate, key=key),
    mount="tls_verify.ogg",
    %vorbis,
    sine()
  )
end

serve(port, "./ssl.cert", "./ssl.key")
serve(other_port, "./ssl_other.cert", "./ssl_other.key")

def stream_url(port) =
  "https://localhost:#{port}/tls_verify.ogg"
end

log_path = file.temp(cleanup=true, "ffmpeg-tls-verify", ".log")
settings.log.file.path := log_path
settings.log.file := true

def hints(port) =
  log.flush()
  list.length(
    list.filter(
      fun (line) ->
        string.contains(
          substring="to accept any certificate",
          line
        )
        and string.contains(substring=stream_url(port), line),
      file.lines(log_path)
    )
  )
end

# The bound is the number of inputs of that URL that verify: a trusted one may
# also hint, once, if one of its handshakes fails under load.
def check_hint(port, max) =
  n = hints(port)
  if
    n < 1 or n > max
  then
    test.fail(
      "#{stream_url(port)}: #{n} hints, expected 1 to #{max}"
    )
  end
end

trusted = ref(false)
opted_out = ref(false)
other_up = ref(false)
self_signed_refusals = ref(0)
other_host_refusals = ref(0)

def check_done() =
  if
    trusted()
    and opted_out()
    and other_up()
    and self_signed_refusals() >= 3
    and other_host_refusals() >= 3
  then
    check_hint(port, 2)
    check_hint(other_port, 1)
    test.pass()
  end
end

def expect_connect(name, connected, s) =
  s.on_connect(
    synchronous=true,
    fun (_) ->
      begin
        print(
          "#{name}: connected"
        )
        connected := true
        check_done()
      end
  )
  output.dummy(fallible=true, s)
end

# A refusal counts only once an input that skips verification reached the same
# server, so it cannot be a server that is not listening yet.
def expect_refused(name, ~server_up, refusals, s) =
  s.on_connect(
    synchronous=true,
    fun (_) ->
      test.fail(
        "#{name}: connected to a server it cannot verify"
      )
  )
  s.on_error(
    synchronous=true,
    fun (err) ->
      if
        server_up()
      then
        atomic(fun () -> refusals := refusals() + 1)
        print(
          "#{name}: refused: #{error.methods(err).message}"
        )
        check_done()
      end
  )
  output.dummy(fallible=true, s)
end

# The ca_file and other host cases assume a TLS backend that honours ca_file
# and checks hosts, as CI's FFmpeg 9 with OpenSSL does: Schannel and FFmpeg 7.1
# with OpenSSL do not, and the bindings do not say which backend is linked.
expect_connect(
  "ca_file",
  trusted,
  input.http(
    poll_delay=0.2,
    string_args=[("ca_file", "./ssl.cert")],
    stream_url(port)
  )
)

expect_connect(
  "tls_verify=0",
  opted_out,
  input.http(poll_delay=0.2, int_args=[("tls_verify", 0)], stream_url(port))
)

expect_connect(
  "other host, tls_verify=0",
  other_up,
  input.http(
    poll_delay=0.2,
    int_args=[("tls_verify", 0)],
    stream_url(other_port)
  )
)

expect_refused(
  "self-signed",
  server_up=opted_out,
  self_signed_refusals,
  input.http(poll_delay=0.2, stream_url(port))
)

expect_refused(
  "other host",
  server_up=other_up,
  other_host_refusals,
  input.http(
    poll_delay=0.2,
    string_args=[("ca_file", "./ssl_other.cert")],
    stream_url(other_port)
  )
)
