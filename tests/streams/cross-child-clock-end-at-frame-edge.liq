%include "../test.liq"

# A child of cross ending its last track exactly at a frame edge is down right
# after its last tick: other outputs in the child clock must still see it end.
settings.frame.duration := 0.02
s = once(sine(duration=1.))

o = output.dummy(fallible=true, s)
o.on_stop(
  synchronous=true,
  fun () ->
    if
      source.time(s) < 1.
    then
      test.fail(
        "output stopped at #{source.time(s)}s, before its source ended"
      )
    else
      test.pass()
    end
)

s = cross(fun (a, b) -> sequence([a.source, b.source]), s)
clock.assign_new(sync="none", [s])
output.dummy(fallible=true, s)

thread.run(
  delay=30.,
  fun () ->
    if
      not test.done()
    then
      test.fail(
        "output in the child clock did not stop"
      )
    end
)
