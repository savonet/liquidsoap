%include "../test.liq"

# X-audiocast source clients (`SOURCE password /mount`) are answered `OK` and
# their stream reaches the source, whatever the case of the mount, and the
# server keeps answering afterwards.
port = 18337
max_wait = 15.
checks = ref(0)

upper = input.harbor(buffer=1., port=port, password="pw", "LIVE")
output.dummy(fallible=true, upper)
lower = input.harbor(buffer=1., port=port, password="pw", "live")
output.dummy(fallible=true, lower)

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

# Reads from `sock` until `marker` arrives, or what was read when it closes or
# stays silent for 10s.
def read_until(sock, marker) =
  data = ref("")
  def rec read() =
    chunk =
      try
        sock.read(timeout=10.)
      catch _ do
        ""
      end
    data := data() ^ chunk
    if
      chunk != "" and not string.contains(substring=marker, data())
    then
      read()
    end
  end

  read()
  data()
end

# Whether `pred` holds within `max_wait` seconds, feeding `sock` with `data`
# in a loop, 4kB at a time, meanwhile.
def holds_while_feeding(sock, data, pred) =
  start = time()
  offset = ref(0)
  held = ref(pred())
  while not held() and time() - start < max_wait do
    length = string.bytes.length(data)
    chunk =
      string.sub(
        encoding="ascii",
        data,
        start=offset(),
        length=min(4096, length - offset())
      )
    sock.write(timeout=1., chunk)
    offset := (offset() + string.bytes.length(chunk)) mod length
    thread.pause(0.05)
    held := pred()

  end
  held()
end

def stream(mount, source) =
  mp3 = file.contents("../streams/file1.mp3")
  sock = connect()
  try
    sock.write(
      "SOURCE pw /#{mount}\r\nx-audiocast-name: test\r\n\r\n"
    )
    reply = read_until(sock, "\r\n")
    check(
      "#{mount}: the X-audiocast source is answered OK: #{string.quote(reply)}",
      string.contains(prefix="OK", reply)
    )
    check(
      "#{mount}: the X-audiocast stream reaches the source",
      holds_while_feeding(sock, mp3, fun () -> source.bytes_read() > 0)
    )
  finally
    sock.close()
  end
end

def run() =
  stream("LIVE", upper)
  stream("live", lower)
  answered =
    process.read(
      "curl -s -m 5 -o /dev/null -w '%{http_code}' " ^
        process.quote("http://127.0.0.1:#{port}/missing")
    )
  check(
    "the server answers afterwards: #{answered}",
    answered == "404"
  )
  if
    checks() != 5
  then
    test.fail(
      "only #{checks()} checks ran"
    )
  end
  test.pass()
end

thread.run(delay=1., run)
