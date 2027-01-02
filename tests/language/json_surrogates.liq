%include "../test.liq"

# A character outside of the basic plane is escaped as two surrogates.
def f() =
  let json.parse (s : string) =
    '"\\ud83d\\ude00 \\uD83D\\uDE00 \\u00e9 \\ud83d"'
  test.equal(
    s,
    "😀 😀 é \uFFFD"
  )
  test.pass()
end

test.check(f)
