%include "../test.liq"

# A transition that fades in a track with a cross duration of zero uses all
# cross read of it: when it gives way, cross must read on for that request.

settings.frame.audio.samplerate := 44100
settings.frame.duration := 0.02
settings.decoder.decoders := ["ffmpeg"]
wav_path = file.temp("GH5779", ".wav")
on_cleanup({file.remove(wav_path)})

def play() =
  def annotated(cross_duration) =
    once(
      single(
        "annotate:liq_cross_duration=#{string.quote(cross_duration)}:#{
          wav_path
        }"
      )
    )
  end

  q = sequence([annotated("0.4"), annotated("0")])

  def fade_transition(a, b) =
    ending = (a.source : source(audio=pcm(stereo)))
    starting = (b.source : source(audio=pcm(stereo)))
    (add(normalize=false, [ending, fade.in(duration=0.3, starting)]) : source)
  end

  s = cross(duration=0., fade_transition, (q : source(audio=pcm(stereo))))
  clock.assign_new(sync="none", [s])
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      if
        abs(source.time(s) - 3.6) > 0.05
      then
        test.fail(
          "stopped at #{source.time(s)}, not at the end of the second track"
        )
      else
        test.pass()
      end
  )
end

w = output.file(fallible=true, %wav(stereo), wav_path, once(sine(duration=2.)))

clock.assign_new(sync="none", [w])
w.on_stop(synchronous=false, play)
