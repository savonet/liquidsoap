%include "../test.liq"

# With settings.harbor.verbose off, no password a client sends reaches the
# log, even at level 5: Basic credentials, `pass` and `password` query
# arguments, the ICY password line, the X-audiocast request line and the
# websocket hello.
log.level := 5
log_path = file.temp("harbor_redact_passwords", ".log")
log.file.path := log_path
log.file := true
on_shutdown(fun () -> file.remove(log_path))
port = 18321

live = input.harbor(port=port, icy=true, password="right-password", "/")
output.dummy(fallible=true, live)

def log_has(s) =
  log.flush()
  string.index(substring=s, file.contents(log_path)) >= 0
end

# Markers are the last line a request logs, so that every line it logs is in
# the file by the final check.
def wait_for_log(label, marker) =
  deadline = time() + 20.
  while not log_has(marker) and time() < deadline do thread.pause(0.1)  end
  if
    not log_has(marker)
  then
    test.fail(
      "#{label}: the request was never logged (#{marker})"
    )
  end
end

def connect(port) =
  sock = socket.unix()
  sock.connect(
    socket.address.internet_address(socket.internet_address("127.0.0.1"), port)
  )
  sock
end

def read_reply(sock) =
  try
    sock.read(timeout=5.)
  catch _ do
    ""
  end
end

# Sends each of `messages`, reading a reply after each, then closes.
def exchange(~port=port, messages) =
  sock = connect(port)
  try
    list.iter(
      fun (message) ->
        begin
          sock.write(message)
          ignore(read_reply(sock))
        end,
      messages
    )
  finally
    sock.close()
  end
end

def byte(n) =
  string.binary.of_int(pad=1, n)
end

# Unmasked text frame with a payload shorter than 126 bytes.
def text_frame(payload) =
  byte(129) ^ byte(string.bytes.length(payload)) ^ payload
end

basic_password = "redact-basic-7Qx"
basic_credentials = string.base64.encode("source:#{basic_password}")
pass_password = "redact-pass-3Kd"
password_password = "redact-password-9Wm"
icy_password = "redact-icy-5Tz"
xaudiocast_password = "redact-xaudiocast-2Lp"
websocket_password = "redact-websocket-8Rv"

def basic_auth() =
  exchange(
    [
      "SOURCE / HTTP/1.0\r\nAuthorization: Basic #{
        basic_credentials
      }\r\nContent-Type: audio/mpeg\r\n\r\n"
    ]
  )
end

# The port and the mount can be registered after the thread starts: the first
# request is retried until it reaches the mount.
def first_request() =
  deadline = time() + 20.
  def attempt() =
    try
      basic_auth()
    catch _ do
      ()
    end
    log_has(
      "Returned 401: wrong auth."
    )
  end

  while not attempt() and time() < deadline do thread.pause(0.2)  end
  wait_for_log(
    "Basic credentials",
    "Returned 401: wrong auth."
  )
end

def run() =
  first_request()

  exchange(
    [
      "GET /admin/metadata?mode=updinfo&mount=/nomount&pass=#{pass_password} \
       HTTP/1.0\r\n\r\n"
    ]
  )
  wait_for_log(
    "pass argument",
    "Returned 400 for '/admin/metadata"
  )

  exchange(
    [
      "GET /redact-probe?password=#{password_password} HTTP/1.0\r\n\r\n"
    ]
  )
  wait_for_log(
    "password argument",
    "Returned 404 for '/redact-probe"
  )

  exchange(port=port + 1, ["#{icy_password}\r\n"])
  wait_for_log(
    "ICY password line",
    "ICY error: invalid password"
  )

  exchange(
    [
      "SOURCE #{xaudiocast_password} /\r\n\r\n"
    ]
  )
  wait_for_log(
    "X-audiocast request line",
    "X-AUDIOCAST (/)"
  )

  exchange(
    [
      "GET / HTTP/1.1\r\nUpgrade: websocket\r\nConnection: \
       Upgrade\r\nSec-WebSocket-Key: \
       dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: \
       13\r\nSec-WebSocket-Protocol: webcast\r\n\r\n",
      text_frame(
        '{"type":"hello","data":{"mime":"audio/mpeg","user":"source","password":"#{
          websocket_password
        }"}}'
      )
    ]
  )
  wait_for_log(
    "websocket hello",
    "Authentication failed!"
  )

  leaked =
    list.filter(
      log_has,
      [
        basic_password,
        basic_credentials,
        pass_password,
        password_password,
        icy_password,
        xaudiocast_password,
        websocket_password
      ]
    )

  if
    leaked != []
  then
    test.fail(
      "passwords in the log: #{leaked}"
    )
  end
  test.pass()
end

thread.run(delay=1., run)
