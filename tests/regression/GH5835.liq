%include "../test.liq"

# Tracks of a source extended with one of its own tracks keep the others.
t = source.tracks(sine())
tracks = source.tracks(source(t.{audio_2 = t.audio}))
first = rms(duration=frame.duration(), source.audio(tracks.audio))
second = rms(duration=frame.duration(), source.audio(tracks.audio_2))

second.on_frame(
  synchronous=true,
  fun () -> if first.rms() > 0. and second.rms() > 0. then test.pass() end
)

output.dummy(first)
output.dummy(second)
