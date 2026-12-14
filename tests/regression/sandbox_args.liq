%include "../test.liq"

# With `args`, the sandbox binary runs with no shell: the program and its
# arguments follow the sandbox's own arguments verbatim, with no shell between.
#
# The stand-in binary prints its arguments, each followed by a NUL byte.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  fake_bwrap = "#{dir}/bwrap"
  file.write(
    perms=0o755,
    data="#!/bin/sh\nprintf '%s\\0' \"$@\"\n",
    fake_bwrap
  )

  marker = "#{dir}/pwned"
  args =
    [
      "$(touch #{marker})",
      "`touch #{marker}`",
      "; touch #{marker}",
      "a b",
      "",
      "line\nbreak",
      "*"
    ]

  settings.sandbox.binary := fake_bwrap
  settings.sandbox := true
  p =
    try
      process.run("liq-program", args=args)
    finally
      settings.sandbox := false
    end

  if
    p.status != "exit" or p.status.code != 0
  then
    test.fail(
      "sandbox stand-in did not run: #{p.status} #{p.status.code} #{
        p.status.description
      } #{p.stderr}"
    )
  end

  fields = string.split(separator="\000", p.stdout)

  # Every argument ends with a NUL byte, which leaves an empty last field.
  received = list.prefix(list.length(fields) - 1, fields)
  expected = ["liq-program", ...args]
  program_position = list.length(received) - list.length(expected)
  if
    program_position <= 0
    or list.rev(list.prefix(list.length(expected), list.rev(received))) !=
      expected
  then
    test.fail(
      "program and arguments are not the verbatim tail: #{received}"
    )
  end

  # The sandbox arguments end with `--dev /dev`: no shell stands in between.
  if
    list.nth(received, program_position - 1) != "/dev"
    or not list.mem("--new-session", received)
  then
    test.fail(
      "unexpected arguments before the program: #{received}"
    )
  end

  if
    file.exists(marker)
  then
    test.fail(
      "an argument was executed"
    )
  end

  test.pass()
end

test.check(check)
