# An enabled sandbox that cannot be applied stops Liquidsoap before any process
# runs outside of it.
settings.sandbox := true
settings.sandbox.binary := "/nonexistent/bwrap"

on_start(
  fun () ->
    begin
      ignore(process.run("true"))
      shutdown()
    end
)

output.dummy(blank())
