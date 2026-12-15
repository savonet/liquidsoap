%include "../test.liq"

# A sandbox binary that fails its trial run is refused with its error output,
# and tried again at the next call once it works.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  stand_in = "#{dir}/bwrap"
  def install(script) =
    file.write(perms=0o755, data="#!/bin/sh\n#{script}\n", stand_in)
  end

  install(
    "echo 'Creating new namespace failed' >&2; exit 1"
  )
  settings.sandbox.binary := stand_in
  settings.sandbox := true

  message =
    try
      ignore(process.run("true"))
      "none"
    catch err do
      "#{err.kind}: #{err.message}"
    end

  if
    not string.contains(
      prefix="sandbox: ",
      message
    )
    or not string.contains(
      substring="Creating new namespace failed",
      message
    )
  then
    settings.sandbox := false
    test.fail(
      "expected the trial error output, got: #{message}"
    )
  end

  install(
    "exit 0"
  )
  p = process.run("true")
  settings.sandbox := false

  if
    p.status != "exit" or p.status.code != 0
  then
    test.fail(
      "working stand-in refused: #{p.status} #{p.stderr}"
    )
  end

  test.pass()
end

test.check(check)
