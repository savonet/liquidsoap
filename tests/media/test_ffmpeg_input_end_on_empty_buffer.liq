%include "../test.liq"

# One second of audio in packets of one frame: the input finds its end while
# its buffer is empty, and must state a track end there.
settings.frame.audio.samplerate := 44100
settings.frame.duration := 0.02

s =
  input.ffmpeg(
    self_sync=false,
    format="lavfi",
    "sine=frequency=440:sample_rate=44100:samples_per_frame=882:duration=1"
  )

clock.assign_new(sync="none", [s])

tracks = ref(0)

def check(_) =
  tracks := tracks() + 1
  if tracks() >= 4 then test.pass() end
end

s.on_track(synchronous=true, check)

output.dummy(fallible=true, s)
