%include "../test.liq"

# Each stdlib wrapper is a muxer with two paths to the source below it: without
# per-cycle caching, streaming cost doubles with each level.
def f() =
  s = ref(sine())
  for _ = 1 to 24 do s := amplify(1., s()) end
  s = s()

  # Reads remaining on every frame, as fade.out and cross do.
  s.on_position(synchronous=true, remaining=true, position=1., fun (_, _) -> ())

  s.on_position(synchronous=true, position=10., fun (_, _) -> test.pass())

  output.dummy(s)
  clock.assign_new(sync="none", [s])

  thread.run(
    delay=60.,
    fun () ->
      test.fail(
        "24 nested amplify did not stream 10s of audio within 60s"
      )
  )
end

test.check(f)
