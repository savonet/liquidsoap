%include "../test.liq"

# `source.dynamic` asks its function several times per tick. An answer changing
# within a tick puts an inline encoder to sleep after it has read its input for
# that tick. Woken again, it must find its input in a new cycle: one still in
# the old cycle is ready and delivers nothing, and the encoder waits forever.

calls = ref(0)
frames = ref(0)
finished = ref(false)

def encode(frequency) =
  ffmpeg.encode.audio(%ffmpeg(%audio(codec = "aac")), sine(frequency))
end

first = encode(440.)
second = encode(880.)

def next() =
  ref.incr(calls)
  calls() / 3 mod 2 == 0 ? first : second
end

s = source.dynamic(track_sensitive=false, next)

test_clock = clock.create(sync="none")
test_clock.unify(s.clock)

s.on_frame(
  synchronous=true,
  fun () ->
    begin
      ref.incr(frames)
      if
        frames() == 100
      then
        finished := true
        test.pass()
      end
    end
)

output.dummy(fallible=true, s)

thread.run(
  delay=30.,
  fun () ->
    if
      not finished()
    then
      test.fail(
        "the encoder is stuck after #{frames()} frames"
      )
    end
)
