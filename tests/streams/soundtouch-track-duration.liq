%include "../test.liq"

# Soundtouch holds audio back while it stretches. All of it must come out when
# a track ends, the last one included: the length is compared to that of the
# same tracks left as they are. See #5815.

tempo = 1.07

def tone() =
  once(sine(duration=1.5, 440.))
end

plain = (file.temp("soundtouch-plain", ".raw"), ref(false))
stretched = (file.temp("soundtouch-stretched", ".raw"), ref(false))

# Both outputs may end in any order: the last one to close its file checks.
def check(output, _) =
  output_done = snd(output)
  output_done := true

  plain_done = snd(plain)
  stretched_done = snd(stretched)

  if
    plain_done() and stretched_done()
  then
    # 16 bits stereo, without a header.
    def duration(output) =
      float(file.size(fst(output))) /
        float(4 * settings.frame.audio.samplerate())
    end

    expected = duration(plain) / tempo
    got = duration(stretched)

    if
      expected == 0. or abs(got - expected) > 0.001
    then
      test.fail("expected #{expected}s of audio, got #{got}s")
    end

    test.pass()
  end
end

def record(recording, s) =
  filename = fst(recording)
  on_cleanup({file.remove(filename)})
  output.file(
    fallible=true,
    on_close=fun (f) -> check(recording, f),
    %wav(stereo = true, header = false),
    filename,
    s
  )
end

record(plain, sequence([tone(), tone()]))
record(
  stretched,
  sequence([soundtouch(tempo=tempo, tone()), soundtouch(tempo=tempo, tone())])
)
