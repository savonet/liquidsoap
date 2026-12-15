%include "../test.liq"

# A bare sandbox binary name is looked up in the search path, never in the
# current directory.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  marker = "#{dir}/ran"
  name = "liq-sandbox-cwd-stand-in"
  file.write(
    perms=0o755,
    data="#!/bin/sh\ntouch #{process.quote(marker)}\n",
    "./#{name}"
  )

  settings.sandbox.binary := name
  settings.sandbox := true
  kind =
    try
      ignore(process.run("true"))
      "none"
    catch err do
      err.kind
    finally
      settings.sandbox := false
      file.remove("./#{name}")
    end

  if
    file.exists(marker)
  then
    test.fail(
      "sandbox binary from the current directory was run"
    )
  end

  if
    kind != "sandbox"
  then
    test.fail(
      "expected a sandbox error, got: #{kind}"
    )
  end

  test.pass()
end

test.check(check)
