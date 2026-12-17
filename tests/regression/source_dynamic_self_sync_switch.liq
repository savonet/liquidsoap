%include "../test.liq"

# Switching to a self_sync source notifies the parents from inside the dynamic
# source's readiness check, and their sync recomputation asks it again.
def f() =
  calls = ref(0)
  inner = sine()
  synced = source.dynamic(self_sync=true, track_sensitive=false, {inner})
  plain = sine()

  def pick() =
    calls := calls() + 1
    calls() > 50 ? synced : plain
  end

  a = source.dynamic(track_sensitive=false, pick)
  s = amplify(1., amplify(1., a))

  s.on_position(
    synchronous=true,
    position=5.,
    fun (_, _) ->
      if
        a.self_sync()
      then
        test.pass()
      else
        test.fail(
          "source.dynamic did not switch to the self_sync source: #{calls()} \
           selections"
        )
      end
  )

  output.dummy(fallible=true, s)
  clock.assign_new(sync="none", [s])

  thread.run(
    delay=60.,
    fun () ->
      test.fail(
        "stream stopped after switching to a self_sync source"
      )
  )
end

test.check(f)
