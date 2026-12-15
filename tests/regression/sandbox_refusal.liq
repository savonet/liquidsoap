%include "../test.liq"

# Enabling the sandbox once Liquidsoap has started is checked at each call: a
# process that cannot be sandboxed is refused, never run outside of it.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  marker = "#{dir}/ran"

  settings.sandbox.binary := "/nonexistent/bwrap"
  settings.sandbox := true
  kind =
    try
      ignore(
        process.run(
          "touch #{process.quote(marker)}"
        )
      )
      "none"
    catch err do
      err.kind
    finally
      settings.sandbox := false
    end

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

  test.pass()
end

test.check(check)
