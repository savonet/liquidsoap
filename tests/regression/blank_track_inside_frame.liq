%include "../test.liq"

# Blank tracks shorter than a frame end on their own sample, in the first frame
# as in any other: what follows them is not delayed.

settings.frame.duration := 0.02
rate = float(settings.frame.audio.samplerate())

def samples(seconds) =
  int(seconds * rate + 0.5)
end

tone = 0.5
pending = ref(0)

def check(~label, ~gaps) =
  ref.incr(pending)
  gaps = list.map(fun (n) -> (n + 0.25) / rate, gaps)
  s =
    sequence(
      merge=true,
      [
        ...list.map(fun (gap) -> once(blank(duration=gap)), gaps),
        once(sine(duration=tone))
      ]
    )

  path = file.temp(cleanup=true, "blank", ".wav")
  clock.assign_new(sync="none", [s])
  o = output.file(fallible=true, %wav(stereo = true), path, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      begin
        expected =
          list.fold(fun (n, gap) -> n + samples(gap), samples(tone), gaps)
        written = (file.size(path) - 44) / 4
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
  label="one track inside the first frame",
  gaps=[500.]
)
check(
  label="several tracks inside one frame",
  gaps=[100., 200., 150.]
)
check(
  label="a track across a frame edge",
  gaps=[1300.]
)

thread.run(
  delay=60.,
  fun () ->
    if
      not test.done()
    then
      test.fail(
        "#{pending()} output(s) did not stop"
      )
    end
)
