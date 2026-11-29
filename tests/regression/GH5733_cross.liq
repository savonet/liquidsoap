%include "../test.liq"

# The crossfaded source runs under a child clock, read by cross between its
# ticks as well as during them.
depth = 30

def rec nest(k, s) =
  if k <= 0 then s else nest(k - 1, amplify(1., s)) end
end

base = sine()
base.on_position(
  synchronous=true,
  position=2.,
  fun (_, _) -> base.insert_metadata(new_track=true, [])
)

s = crossfade(amplify(1., nest(depth, base)))

thread.run(
  delay=60.,
  fun () ->
    test.fail(
      "5 tracks not produced within 60s"
    )
)

tracks = ref(0)
s.on_track(
  synchronous=true,
  fun (_) ->
    begin
      tracks := tracks() + 1
      if tracks() >= 5 then test.pass() end
    end
)

clock.assign_new(sync="none", [s])
output.dummy(fallible=true, s)
