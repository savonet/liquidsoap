%include "../test.liq"

# Two operators reading one source through a shared child clock: the one read
# first finds the end of the file and takes the source down. The other has to
# pass that end on too.

settings.frame.duration := 0.02

src = once(single("synth:shape=sine,duration=4."))
first = source.tracks(stretch(ratio=1., src))
second = source.tracks(blank.eat(src))
s = source({audio = first.audio, audio_2 = second.audio})
clock.create(sync="none").unify(s.clock)
o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)
