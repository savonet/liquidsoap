%include "../test.liq"

# An ICY source client whose authentication takes longer than
# settings.harbor.header_timeout still connects: its headers, sent after the
# server's OK2, get a deadline of their own.
settings.harbor.header_timeout := 2.
port = 18301

def auth(_) =
  thread.pause(3.)
  true
end

live = input.harbor(port=port, icy=true, auth=auth, "/")
output.dummy(fallible=true, live)

def connect() =
  sock = socket.unix()
  sock.connect(
    socket.address.internet_address(
      socket.internet_address("127.0.0.1"),
      port + 1
    )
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

def run() =
  sock = connect()
  try
    sock.write("pw\r\n")
    ok = read_until(sock, "\r\n\r\n")
    if
      not string.contains(prefix="OK2", ok)
    then
      test.fail(
        "no OK2 after the password: #{ok}"
      )
    end
    sock.write(
      "content-type: audio/mpeg\r\n\r\n"
    )
    reply = read_until(sock, "\r\n\r\n")
    if
      not string.contains(
        prefix="ICY 200",
        reply
      )
    then
      test.fail(
        "a slowly authenticated ICY client is admitted: #{reply}"
      )
    end
  finally
    sock.close()
  end
  test.pass()
end

thread.run(delay=1., run)
