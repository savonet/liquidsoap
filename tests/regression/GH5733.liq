%include "../test.liq"

# Each amplify muxes two sources leading back to the one below it, so asking
# every level for its remaining time walks the graph 2^depth times per frame.
depth = 30

def rec nest(k, s) =
  source.methods(s).on_position(
    synchronous=true,
    remaining=true,
    position=0.,
    fun (_, _) -> ()
  )
  if k <= 0 then s else nest(k - 1, amplify(1., s)) end
end

s = amplify(1., nest(depth, sine()))

thread.run(
  delay=60.,
  fun () ->
    test.fail(
      "10s of stream not produced within 60s"
    )
)

s.on_position(synchronous=true, position=10., fun (_, _) -> test.pass())
clock.assign_new(sync="none", [s])
output.dummy(s)
