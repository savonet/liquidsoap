%include "../test.liq"

# `track.audio.stretch` returns its own track, also when its source has others.

ratio = 1.5
tone = source.tracks(sine(duration=1., 440.)).audio
s =
  source(
    {
      audio = tone,
      audio_2 = tone,
      video = source.tracks(blank(duration=1.)).video
    }
  )
s = source.audio(track.audio.stretch(ratio=ratio, source.tracks(s).audio))
s = once(s)

test_clock = clock.create(sync="none")
test_clock.unify(s.clock)

output_file = file.temp("stretch-single-track", ".raw")
on_cleanup({file.remove(output_file)})

def check(_) =
  # 16 bits stereo, without a header.
  duration =
    float(file.size(output_file)) / float(4 * settings.frame.audio.samplerate())
  if
    abs(duration - ratio) > 0.05
  then
    test.fail(
      "expected #{ratio}s of audio, got #{duration}s"
    )
  else
    test.pass()
  end
end

output.file(fallible=true, on_close=check, %wav(header = false), output_file, s)
