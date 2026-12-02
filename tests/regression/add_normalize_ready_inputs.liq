%include "../test.liq"

# Normalization divides by the weights of the inputs that are ready: once the
# short input ends, the long one plays at full amplitude.

short = once(sine(duration=0.5))
long = once(sine(duration=1.5))
s = add([short, long])
s = peak(duration=0.1, s)
late_peak = ref(0.)
s.on_frame(
  synchronous=true,
  fun () ->
    if source.time(s) > 1. then late_peak := max(late_peak(), s.peak()) end
)

clock.assign_new(sync="none", [s])
o = output.dummy(fallible=true, s)
o.on_stop(
  synchronous=true,
  fun () ->
    if
      late_peak() < 0.9
    then
      test.fail(
        "peak #{late_peak()} once the short input ended, expected about 1."
      )
    else
      test.pass()
    end
)
