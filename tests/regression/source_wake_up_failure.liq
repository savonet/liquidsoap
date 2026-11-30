%include "../test.liq"

# input.harbor fails to start on a port already in use: the sources woken
# before it in the same operator must be put back to sleep.
blocker = socket.unix()
blocker.bind(
  socket.address.internet_address(socket.internet_address.any, 47130)
)
blocker.listen(5)

s = sine()
h = input.harbor("/live", port=47130)
o = output.dummy(fallible=true, fallback([s, h]))

failed = ref(false)
clock.assign_new(on_error=fun (_) -> failed := true, [o])

def check() =
  if
    not failed()
  then
    test.fail(
      "input.harbor did not fail to start"
    )
  elsif
    source.is_up(s)
  then
    test.fail(
      "sine was left up after input.harbor failed to start"
    )
  else
    blocker.close()
    test.pass()
  end
end

thread.run(delay=1., check)
