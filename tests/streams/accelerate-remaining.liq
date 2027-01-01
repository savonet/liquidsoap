%include "../test.liq"

# `remaining` on `accelerate` counts what is played, after dropping frames.
# Ratios below 1 do not slow the source down.

settings.frame.duration := 0.02

checked = ref(0)

def check(~ratio, ~duration) =
  s = accelerate(ratio=ratio, randomize=0., sine(duration=60.))
  s.on_position(
    synchronous=true,
    position=1.,
    allow_partial=false,
    fun (_, _) ->
      begin
        expected = duration - s.elapsed()
        remaining = s.remaining()
        if
          abs(remaining - expected) > 0.05
        then
          test.fail(
            "ratio #{ratio}: remaining is #{remaining}, expected #{expected}"
          )
        end
        checked := checked() + 1
        if checked() == 2 then test.pass() end
      end
  )
  s
end

# In a single clock, callbacks run one after the other.
output.dummy(
  fallible=true,
  add([check(ratio=2., duration=30.), check(ratio=0.5, duration=60.)])
)
