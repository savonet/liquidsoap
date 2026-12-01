%include "../test.liq"

# A track that starts inside a frame on one input of `add` plays from that
# sample: the stream is exactly as long as that input, whichever position the
# input has in the list. The other input keeps what lies past the cut.

rate = float(settings.frame.audio.samplerate())

def samples(seconds) =
  int(seconds * rate + 0.5)
end

gap = 3654.25 / rate
tone = 0.5
pending = ref(0)

def check(~label, ~first, ~other_length=tone / 2.) =
  ref.incr(pending)
  delayed =
    sequence(merge=true, [blank(duration=gap), once(sine(duration=tone))])
  other = once(blank(duration=other_length))
  s = add(normalize=false, first ? [delayed, other] : [other, delayed])
  out = file.temp(cleanup=true, "add", ".wav")
  clock.assign_new(sync="none", [s])
  o = output.file(fallible=true, %wav(stereo = true), out, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      begin
        expected = max(samples(gap) + samples(tone), samples(other_length))
        written = (file.size(out) - 44) / 4
        if
          written != expected
        then
          test.fail(
            "#{label}: #{written} samples written, expected #{expected}"
          )
        end

        # Each output runs on its own clock, so the callbacks may run at once.
        if
          atomic(
            {
              pending := pending() - 1
              pending() == 0
            }
          )
        then
          test.pass()
        end
      end
  )
end

check(
  label="delayed input first",
  first=true
)
check(
  label="delayed input last",
  first=false
)
check(
  label="other input outlasts the delayed one",
  first=true,
  other_length=2. * tone
)
