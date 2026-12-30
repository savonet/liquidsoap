%include "../test.liq"

# Resampling holds audio back. A track mark must still come out after all the
# audio of its track: here, `cross` must not find the end of the tone at the
# start of the silent track that follows it. See #5815.

ratio = 1.07
track_duration = 1.5
cross_duration = 0.5

checked = ref(0)
loudest = ref(0.)

def transition(_, incoming) =
  s = rms(duration=frame.duration(), incoming.source)
  s.on_frame(
    synchronous=true,
    fun () ->
      begin
        ref.incr(checked)
        loudest := max(loudest(), s.rms())
      end
  )
  s
end

s =
  sequence(
    [
      once(sine(duration=track_duration, 440.)),
      once(blank(duration=track_duration))
    ]
  )
s = source.audio(track.audio.stretch(ratio=ratio, source.tracks(s).audio))
s = cross(duration=cross_duration, transition, s)

output_file = file.temp("stretch-track-boundary", ".raw")
on_cleanup({file.remove(output_file)})

def check(_) =
  if
    checked() == 0
  then
    test.fail(
      "the incoming track was never checked"
    )
  end

  if
    loudest() > 0.001
  then
    test.fail(
      "the incoming track carries the previous one: rms #{loudest()}"
    )
  end

  # 16 bits stereo, without a header.
  duration =
    float(file.size(output_file)) / float(4 * settings.frame.audio.samplerate())
  expected = 2. * track_duration * ratio - cross_duration

  if
    abs(duration - expected) > 0.001
  then
    test.fail(
      "expected #{expected}s of audio, got #{duration}s"
    )
  end

  test.pass()
end

output.file(
  fallible=true,
  on_close=check,
  %wav(stereo = true, header = false),
  output_file,
  s
)
