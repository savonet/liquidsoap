%include "../test.liq"

# The gain `add` applies to an input reaches only the mix: another reader of
# that input in the same frame gets it unchanged.

shared = once(sine(duration=1.))
mixed = add(normalize=true, [shared, blank()])
direct = peak(duration=0.1, shared)
direct_peak = ref(0.)
direct.on_frame(
  synchronous=true,
  fun () -> direct_peak := max(direct_peak(), direct.peak())
)

clock.assign_new(sync="none", [mixed, direct])

# The mix is read first in each frame.
output.dummy(fallible=true, mixed)
o = output.dummy(fallible=true, direct)
o.on_stop(
  synchronous=true,
  fun () ->
    if
      direct_peak() < 0.9
    then
      test.fail(
        "direct reader peak #{direct_peak()}, expected about 1."
      )
    else
      test.pass()
    end
)
