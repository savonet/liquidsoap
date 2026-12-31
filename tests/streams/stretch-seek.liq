%include "../test.liq"

# `seek` and `remaining` on `stretch` count what is played, after stretching.

settings.frame.duration := 0.1

s = stretch(ratio=2., sine(duration=4.))

def check() =
  elapsed = s.elapsed()
  if
    elapsed == 0.
  then
    test.almost_equal(digits=2, s.seek(1.), 1.)
  else
    # 8s once stretched, less the seek.
    test.almost_equal(digits=2, s.remaining(), 8. - 1. - elapsed)
  end
  if elapsed >= 0.9 then test.pass() end
end

s.on_frame(synchronous=true, check)

output.dummy(fallible=true, s)
