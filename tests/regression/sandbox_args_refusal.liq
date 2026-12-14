%include "../test.liq"

# With `args`, a process that cannot be sandboxed is refused, never run outside
# of the sandbox, and a program name that the sandbox binary would read as one
# of its options is refused too.
def run_sandboxed(~binary, program, args) =
  settings.sandbox.binary := binary
  settings.sandbox := true
  try
    ignore(process.run(program, args=args))
    "none"
  catch err do
    err.kind
  finally
    settings.sandbox := false
  end
end

def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  marker = "#{dir}/ran"
  kind = run_sandboxed(binary="/nonexistent/bwrap", "touch", [marker])
  if
    file.exists(marker)
  then
    test.fail(
      "process ran with an unusable sandbox"
    )
  end

  if
    kind != "sandbox"
  then
    test.fail(
      "expected a sandbox error, got: #{kind}"
    )
  end

  fake_bwrap = "#{dir}/bwrap"
  file.write(
    perms=0o755,
    data="#!/bin/sh\nexit 0\n",
    fake_bwrap
  )
  kind = run_sandboxed(binary=fake_bwrap, "--bind", ["/", "/", "touch", marker])
  if
    kind != "invalid"
  then
    test.fail(
      "expected an invalid error for an option-like program, got: #{kind}"
    )
  end

  test.pass()
end

test.check(check)
