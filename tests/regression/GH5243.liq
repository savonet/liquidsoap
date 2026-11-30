# A buffer that is no longer read must release its source, and the server
# commands of that source.
%include "../test.liq"

s = blank.strip(id="gh5243_strip", sine())
b = buffer(id="gh5243_buffer", s)
reader = ref((b : source))
output.dummy(mksafe(source.dynamic(reader)))

def has_command() =
  list.exists(
    fun (c) -> c.name == "gh5243_strip.is_stripping",
    server.commands()
  )
end

def rec wait_released(~deadline) =
  if
    not s.is_up() and not has_command()
  then
    test.pass()
  elsif
    time() > deadline
  then
    test.fail(
      "buffer not released: source up: #{s.is_up()}, command registered: #{
        has_command()
      }"
    )
  else
    thread.run(delay=0.1, {wait_released(deadline=deadline)})
  end
end

def check() =
  if
    not s.is_up()
  then
    test.fail(
      "source not up while the buffer is read"
    )
  end
  if
    not has_command()
  then
    test.fail(
      "command missing while the buffer is read"
    )
  end
  reader := blank()
  wait_released(deadline=time() + 5.)
end

thread.run(delay=2., check)
