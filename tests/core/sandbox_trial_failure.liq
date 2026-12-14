# A sandbox binary that is installed but cannot create a sandbox stops
# Liquidsoap before any process runs outside of it.
settings.sandbox := true
settings.sandbox.binary := "false"

on_start(
  fun () ->
    begin
      ignore(process.run("true"))
      shutdown()
    end
)

output.dummy(blank())
