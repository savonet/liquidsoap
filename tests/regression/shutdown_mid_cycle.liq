%include "../test.liq"

# A shutdown stops the clock in the middle of a cycle: add reads its inputs
# once they are not ready, and delivers an empty segment.

first = sine()
second = sine()
s = add([first, second])

def wait_until_stopped() =
  deadline = time() + 10.
  def rec loop() =
    if
      first.is_ready() and time() < deadline
    then
      thread.pause(0.05)
      loop()
    end
  end
  loop()
end

s.on_frame(
  synchronous=true,
  before=true,
  fun () ->
    if
      not test.done() and s.time() > 0.5
    then
      test.pass()
      wait_until_stopped()
    end
)

output.dummy(s)
