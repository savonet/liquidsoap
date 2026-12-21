%include "../test.liq"

# Soundtouch holds audio back while it stretches. A track mark must still come
# out after all the audio of its track: here, `cross` must not find the end of
# the tone at the start of the silent track that follows it. See #5815.

tempo = 1.07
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
s = soundtouch(tempo=tempo, s)
s = cross(duration=cross_duration, transition, s)

def check() =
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

  test.pass()
end

o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, check)
