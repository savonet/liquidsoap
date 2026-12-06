%include "../test.liq"

# A file track a whole number of frames long ends on an empty read of its
# decoder, where metadata.map and cross must not stop the output.

settings.frame.audio.samplerate := 44100
settings.frame.duration := 0.02
wav_path = file.temp("GH5775", ".wav")
on_cleanup({file.remove(wav_path)})

def play() =
  q = sequence([once(single(wav_path)), once(sine(duration=2.))])
  q = metadata.map(update=true, strip=true, fun (_) -> [("x", "1")], q)
  s = cross(duration=0., fun (a, b) -> sequence([a.source, b.source]), q)
  clock.assign_new(sync="none", [s])
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      if
        abs(source.time(s) - 4.) > 0.05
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
