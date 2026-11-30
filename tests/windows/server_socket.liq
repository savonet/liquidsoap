# Run on a native Windows runner against the packaged build: Wine has no
# AF_UNIX support, so this cannot run in the cross-compilation container.
log.level.set(3)
log.stdout.set(true)
log.file.set(false)

socket_path = file.temp("liq", ".sock")
file.remove(socket_path)
settings.server.socket.set(true)
settings.server.socket.path.set(socket_path)

done = ref(false)

def fail(msg) =
  print(
    "FAIL: #{msg}"
  )
  shutdown(code=1)
end

def rec connect(attempts) =
  try
    socket.unix.client(socket_path)
  catch err do
    if attempts == 0 then error.raise(err) end
    thread.pause(0.1)
    connect(attempts - 1)
  end
end

def rec read_reply(s, reply, attempts) =
  if
    string.contains(substring="END", reply)
  then
    reply
  elsif
    attempts == 0
  then
    error.raise(
      error.failure,
      "no END in reply: #{string.quote(reply)}"
    )
  else
    read_reply(s, reply ^ s.read(timeout=1.), attempts - 1)
  end
end

def check() =
  try
    s = connect(50)
    s.write("version\n")
    reply = read_reply(s, "", 10)
    s.close()
    if
      string.contains(substring="Liquidsoap", reply)
    then
      print(
        "PASS: #{string.quote(reply)}"
      )
      done := true
      shutdown()
    else
      fail(
        "unexpected reply: #{string.quote(reply)}"
      )
    end
  catch err do
    fail("#{err}")
  end
end

thread.run(delay=0.5, check)
thread.run(delay=30., fun () -> if not done() then fail("timeout") end)
output.dummy(blank())
