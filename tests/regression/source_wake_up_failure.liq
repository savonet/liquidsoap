%include "../test.liq"

# A source failing to start must put back to sleep the children it had woken,
# whether the failure comes from a child or from one of its own callbacks.
blocker = socket.unix()
blocker.bind(
  socket.address.internet_address(socket.internet_address.any, 47130)
)
blocker.listen(5)

child_failure = sine()
h = input.harbor("/live", port=47130)
o1 = output.dummy(fallible=true, fallback([child_failure, h]))
child_failed = ref(false)
clock.assign_new(on_error=fun (_) -> child_failed := true, [o1])

# The output fails on its empty content type after its child is woken.
output_failure = sine()
o2 = output.dummy(fallible=true, source.drop.audio(output_failure))
output_failed = ref(false)
clock.assign_new(on_error=fun (_) -> output_failed := true, [o2])

def rec check(deadline) =
  if
    child_failed() and output_failed()
  then
    if
      source.is_up(child_failure)
    then
      test.fail(
        "sine was left up after input.harbor failed to start"
      )
    elsif
      source.is_up(output_failure)
    then
      test.fail(
        "sine was left up after its output failed to start"
      )
    else
      blocker.close()
      test.pass()
    end
  elsif
    time() > deadline
  then
    test.fail(
      "wake up failures not reported: child: #{child_failed()}, output: #{
        output_failed()
      }"
    )
  else
    thread.run(delay=0.1, {check(deadline)})
  end
end

thread.run(delay=0.1, {check(time() + 10.)})
