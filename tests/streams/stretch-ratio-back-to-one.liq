%include "../test.liq"

# At ratio 1., `stretch` does not resample. Audio held from the previous ratio
# must come out at the change, not at the end of the track: here, no tone may be
# heard once the silence has started. See #5815.

frames = ref(0)

def ratio() =
  ref.incr(frames)
  frames() < 25 ? 1.07 : 1.
end

s = once(sequence(merge=true, [sine(duration=1., 440.), blank(duration=1.)]))

# The silence added after the track completes the last frame `rms` measures.
s = sequence(merge=true, [stretch(ratio=ratio, s), once(blank(duration=0.5))])
s = rms(duration=frame.duration(), s)

checked = ref(0)
loudest = ref(0.)
s.on_frame(
  synchronous=true,
  fun () ->
    # The tone ends before 1.1s.
    if
      source.time(s) > 1.2
    then
      ref.incr(checked)
      loudest := max(loudest(), s.rms())
    end
)

o = output.dummy(fallible=true, s)
o.on_stop(
  synchronous=true,
  fun () ->
    if
      checked() == 0
    then
      test.fail(
        "the silence was never checked"
      )
    elsif
      loudest() > 0.001
    then
      test.fail(
        "the silence carries the tone: rms #{loudest()}"
      )
    else
      test.pass()
    end
)
