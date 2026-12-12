%include "../test.liq"

# `debug.is_ready` is ready with nothing to deliver, on purpose.
settings.source.strict := false

s = debug.is_ready(sine(duration=0.2))

s = source.dynamic(track_sensitive=false, {s})

o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)
