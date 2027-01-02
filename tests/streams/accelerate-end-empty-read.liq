%include "../test.liq"

# A file of a whole number of frames only ends when it is read once more, which
# brings nothing: the last frame must not have been dropped for it.

settings.frame.duration := 0.02

s =
  accelerate(
    ratio=2.,
    randomize=0.,
    once(single("synth:shape=sine,duration=4."))
  )
clock.create(sync="none").unify(s.clock)
o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)
