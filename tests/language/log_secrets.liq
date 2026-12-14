%include "../test.liq"

# Every occurrence of a value in settings.log.secrets is logged as
# `<redacted>`, the longest value first.
log_path = file.temp("log_secrets", ".log")
log.file.path := log_path
log.file := true
on_shutdown(fun () -> file.remove(log_path))
settings.log.secrets := ["s3cr3t", "s3cr3t-long", ""]

def f() =
  log.important(
    label="redact",
    "a=s3cr3t-long b=s3cr3t c=s3cr3t kept"
  )
  log.flush()
  contents = file.contents(log_path)
  expected =
    "a=<redacted> b=<redacted> c=<redacted> kept"
  if
    string.index(substring=expected, contents) < 0
  then
    test.fail(
      "no redacted line (#{expected})"
    )
  end
  if
    string.index(substring="s3cr3t", contents) >= 0
  then
    test.fail(
      "a redacted value reached the log"
    )
  end
  test.pass()
end

test.check(f)
