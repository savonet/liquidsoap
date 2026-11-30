%include "../test.liq"

def f() =
  s = sine()
  output.dummy(s)
  b = source.methods(s)

  test.equal(source.id(s), b.id())
  test.equal(source.fallible(s), b.fallible)
  test.equal(source.is_ready(s), b.is_ready())
  test.equal(source.is_up(s), b.is_up())
  test.equal(source.remaining(s), b.remaining())
  test.equal(source.elapsed(s), b.elapsed())
  test.equal(source.duration(s), b.duration())
  test.equal(source.time(s), b.time())
  test.equal(source.seek(s, 1.), b.seek(1.))
  source.skip(s)

  test.pass()
end

test.check(f)
