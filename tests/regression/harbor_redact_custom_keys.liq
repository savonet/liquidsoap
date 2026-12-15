%include "../test.liq"

# A query argument named in settings.harbor.redacted_keys is logged as
# `<redacted>`, matched case-insensitively.
log.level := 5
log_path = file.temp("harbor_redact_custom_keys", ".log")
log.file.path := log_path
log.file := true
on_shutdown(fun () -> file.remove(log_path))
settings.harbor.redacted_keys := [...settings.harbor.redacted_keys(), "Token"]
port = 18340
secret = "custom-key-secret"

live = input.harbor(port=port, password="right-password", "/")
output.dummy(fallible=true, live)

def log_contents() =
  log.flush()
  file.contents(log_path)
end

def log_has(s) =
  string.index(substring=s, log_contents()) >= 0
end

# The harbor may not be listening yet when the check starts.
def connect() =
  deadline = time() + 20.
  def rec attempt() =
    sock = socket.unix()
    try
      sock.connect(
        socket.address.internet_address(
          socket.internet_address("127.0.0.1"),
          port
        )
      )
      sock
    catch err do
      sock.close()
      if time() > deadline then error.raise(err) end
      thread.pause(0.1)
      attempt()
    end
  end
  attempt()
end

def request() =
  sock = connect()
  try
    sock.write(
      "GET /redact-custom?token=#{secret}&song=kept HTTP/1.0\r\n\r\n"
    )
    ignore(
      try
        sock.read(timeout=5.)
      catch _ do
        ""
      end
    )
  finally
    sock.close()
  end
end

def check() =
  request()
  expected =
    "Returned 404 for '/redact-custom?token=<redacted>&song=kept'"
  deadline = time() + 20.
  while not log_has(expected) and time() < deadline do thread.pause(0.1)  end
  if
    not log_has(expected)
  then
    test.fail(
      "no redacted line (#{expected})"
    )
  end
  if
    log_has(secret)
  then
    test.fail(
      "the custom key's value reached the log"
    )
  end
  test.pass()
end

thread.run(delay=0.5, check)
