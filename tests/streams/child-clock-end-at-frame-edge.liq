%include "../test.liq"

# A child ending its last track exactly at a frame edge is down right after its
# last tick: other outputs in the child clock must still see it end.
s = once(sine(duration=1.))

o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)

s = stretch(ratio=2., s)
clock.assign_new(sync="none", [s])
output.dummy(fallible=true, s)

thread.run(
  delay=30.,
  fun () ->
    test.fail(
      "output in the child clock did not stop"
    )
)
