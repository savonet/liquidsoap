%include "../test.liq"

# The last frame of the source is played: dropping it leaves a ready source with
# nothing to deliver, which `settings.source.strict` turns into a failure.

settings.frame.duration := 0.02

s = accelerate(ratio=2., randomize=0., once(sine(duration=4.)))
clock.create(sync="none").unify(s.clock)
o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)
