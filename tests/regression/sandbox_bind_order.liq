%include "../test.liq"

# A read-only directory nested in a read/write one is mounted after it, so that
# it stays read-only. The stand-in binary prints its arguments, one per line.
def check() =
  dir = file.temp_dir(cleanup=true, "liq-sandbox", "")
  stand_in = "#{dir}/bwrap"
  file.write(
    perms=0o755,
    data="#!/bin/sh\nprintf '%s\\n' \"$@\"\n",
    stand_in
  )

  parent = "#{dir}/rw"
  child = "#{dir}/rw/ro"
  settings.sandbox.binary := stand_in
  settings.sandbox := true
  p = process.run(rwdirs=[parent], rodirs=[child, "/"], "true")
  settings.sandbox := false

  args = string.split(separator="\n", p.stdout)
  def mount_position(flag, path) =
    position = ref(-1)
    list.iter(
      fun (entry) ->
        begin
          let (n, arg) = entry
          if
            position() < 0
            and arg == flag
            and n + 1 < list.length(args)
            and list.nth(args, n + 1) == path
          then
            position := n
          end
        end,
      list.indexed(args)
    )
    position()
  end

  root = mount_position("--ro-bind", "/")
  parent = mount_position("--bind", parent)
  child = mount_position("--ro-bind", child)
  if
    root < 0 or parent < 0 or child < 0
  then
    test.fail(
      "missing mount (/: #{root}, parent: #{parent}, child: #{child}): #{args}"
    )
  end

  if
    not (root < parent and parent < child)
  then
    test.fail(
      "mounts out of order (/: #{root}, parent: #{parent}, child: #{child}): #{
        args
      }"
    )
  end

  test.pass()
end

test.check(check)
