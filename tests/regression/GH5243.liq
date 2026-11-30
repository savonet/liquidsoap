# A buffer nobody reads must release its source and that source's server
# commands, and work again once it is read again.
%include "../test.liq"

loud = ref(true)
s =
  blank.strip(
    id="gh5243_strip",
    max_blank=0.2,
    amplify({loud() ? 1. : 0.}, sine())
  )

b = buffer(id="gh5243_buffer", s)
reader = ref((b : source))
output.dummy(mksafe(source.dynamic(reader)))

def has_command() =
  list.exists(
    fun (c) -> c.name == "gh5243_strip.is_stripping",
    server.commands()
  )
end

def state() =
  "source up: #{s.is_up()}, command registered: #{has_command()}, stripping: #{
    s.is_blank()
  }, buffered: #{b.buffer_length()}"
end

def rec wait_until(~deadline, what, cond, next) =
  if
    cond()
  then
    next()
  elsif
    time() > deadline
  then
    test.fail(
      "#{what}: #{state()}"
    )
  else
    thread.run(delay=0.1, {wait_until(deadline=deadline, what, cond, next)})
  end
end

def wait(what, cond, next) =
  wait_until(deadline=time() + 5., what, cond, next)
end

def resumed() =
  wait(
    "source not resumed after a blank, once read again",
    {not s.is_blank() and b.is_ready()},
    test.pass
  )
end

def stripping() =
  loud := true
  resumed()
end

def read_again() =
  wait(
    "buffer not read again",
    {s.is_up() and has_command() and b.is_ready()},
    fun () ->
      begin
        loud := false
        wait(
          "silence not detected",
          {s.is_blank()},
          stripping
        )
      end
  )
end

def released() =
  wait(
    "buffer not released",
    {not s.is_up() and not has_command()},
    fun () ->
      begin
        if
          b.buffer_length() != 0
        then
          test.fail(
            "stale data: #{state()}"
          )
        end
        reader := b
        read_again()
      end
  )
end

def check() =
  if
    not s.is_up() or not has_command()
  then
    test.fail(
      "buffer not set up: #{state()}"
    )
  end
  reader := blank()
  released()
end

thread.run(delay=2., check)
