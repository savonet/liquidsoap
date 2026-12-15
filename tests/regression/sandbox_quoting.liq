%include "../test.liq"

# The shell that runs the sandbox command line must pass every argument to the
# sandbox binary verbatim, never expanding data the script quoted.
#
# The stand-in binary prints its arguments, one per line.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  fake_bwrap = "#{dir}/bwrap"
  file.write(
    perms=0o755,
    data="#!/bin/sh\nprintf '%s\\n' \"$@\"\n",
    fake_bwrap
  )

  cmd_marker = "#{dir}/cmd-expanded"
  env_marker = "#{dir}/env-expanded"
  dir_marker = "#{dir}/dir-expanded"
  cmd =
    "echo #{
      process.quote(
        '$(touch #{cmd_marker})'
      )
    }"
  env_value =
    "$(touch #{env_marker})"
  rw_dir =
    "#{dir}/$(touch #{dir_marker})"

  settings.sandbox.binary := fake_bwrap
  settings.sandbox.setenv := ["LIQ_PAYLOAD=#{env_value}"]
  settings.sandbox := true
  p = process.run(rwdirs=[rw_dir], cmd)
  settings.sandbox := false

  if
    p.status != "exit" or p.status.code != 0
  then
    test.fail(
      "sandbox stand-in did not run: #{p.status} #{p.status.code} #{p.stderr}"
    )
  end

  args =
    list.filter(fun (arg) -> arg != "", string.split(separator="\n", p.stdout))
  list.iter(
    fun (marker) ->
      if
        file.exists(marker)
      then
        test.fail(
          "outer shell expanded a sandbox argument: #{marker} exists"
        )
      end,
    [cmd_marker, env_marker, dir_marker]
  )

  def expect_arg(arg) =
    if
      not list.mem(arg, args)
    then
      test.fail(
        "argument #{string.quote(arg)} not passed verbatim, got: #{args}"
      )
    end
  end

  expect_arg(cmd)
  expect_arg(env_value)
  expect_arg(rw_dir)

  if
    list.last(args) != cmd
  then
    test.fail(
      "wrapped command is not the last argument: #{args}"
    )
  end

  test.pass()
end

test.check(check)
