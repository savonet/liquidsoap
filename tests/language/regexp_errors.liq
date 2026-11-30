%include "../test.liq"

def error_message(descr) =
  try
    ignore(regexp(descr))
    null
  catch err do
    err.message
  end
end

def check(descr, expected) =
  message = error_message(descr)
  if
    message == null
    or not string.contains(substring=expected, null.get(message))
  then
    test.fail(
      "regexp(#{string.quote(descr)}) error: expected #{expected}, got #{
        message
      }"
    )
  end
end

def f() =
  check(
    "\\PL+",
    "Unicode character properties"
  )
  check("(?=a)b", "Lookarounds")
  check(
    "(a",
    "syntax error"
  )
  check("(a)\\1", "Backreferences")
  test.pass()
end

test.check(f)
