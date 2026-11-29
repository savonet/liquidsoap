%include "../test.liq"

# A child-clock operator skipped mid-track drops what it holds of that track.
#
# The jingle ends inside a frame, so `music` holds the rest of each frame.

tracks =
  sequence([sine(amplitude=0.8, duration=60., 440.), sine(amplitude=0.1, 660.)])

music = blank.eat(tracks)

jingle = once(sine(amplitude=0.1, duration=0.51, 220.))
autodj = fallback([jingle, music])

live_on = ref(false)
left = ref(false)

music.on_position(synchronous=true, position=1., fun (_, _) -> live_on := true)

live = source.available(sine(amplitude=0.1, 330.), live_on)

live.on_position(
  synchronous=true,
  position=1.,
  fun (_, _) ->
    begin
      live_on := false
      left := true
    end
)

radio =
  fallback([live.{track_sensitive = false}, autodj.{track_sensitive = false}])

radio = peak(duration=settings.frame.duration(), radio)

frames = ref(0)
max_peak = ref(0.)

def check() =
  if
    left()
  then
    frames := frames() + 1
    max_peak := max(max_peak(), radio.peak())
    if
      frames() > 100
    then
      if
        max_peak() < 0.5
      then
        test.pass()
      else
        test.fail(
          "skipped track heard on re-selection, peak: #{max_peak()}"
        )
      end
    end
  end
end

radio.on_frame(synchronous=true, before=false, check)

o = output.dummy(fallible=true, radio)
clock.assign_new(sync="none", [o])
