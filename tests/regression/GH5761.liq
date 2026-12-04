%include "../test.liq"

# A transition whose incoming side starts after a blank that ends inside a
# frame, past where the ending track stops in its frame: the output must not
# stop at the seam.

settings.frame.audio.samplerate := 44100
settings.frame.duration := 0.02
pending = ref(0)

def check(samples) =
  ref.incr(pending)
  q =
    sequence(
      [
        once(sine(duration=5.)),
        once(sine(880., duration=3.0123)),
        once(sine(duration=4.))
      ]
    )

  def transition(a, b) =
    a = (a.source : source(audio=pcm(stereo)))
    b = (b.source : source(audio=pcm(stereo)))
    (
      add(
        normalize=false,
        [a, sequence(merge=true, [blank(duration=samples / 44100.), b])]
      )
    :
      source
    )
  end

  s = cross(duration=0.3, transition, q)
  clock.assign_new(sync="none", [s])
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      begin
        if
          source.time(s) < 11.
        then
          test.fail(
            "delay of #{samples} samples: output stopped at #{source.time(s)}"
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

list.iter(check, [536., 588., 609., 4100.])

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
