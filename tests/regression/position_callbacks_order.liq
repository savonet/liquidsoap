%include "../test.liq"

# All three fire on the first frame.
s = sine(duration=5.)
order = ref([])

def record(name) =
  fun (_, _) -> order := [...order(), name]
end

s.on_position(synchronous=true, remaining=true, position=10., record("a"))
s.on_position(synchronous=true, position=0., record("b"))
s.on_position(synchronous=true, remaining=true, position=10., record("c"))

def check(_, _) =
  if
    order() == ["a", "b", "c"]
  then
    test.pass()
  else
    test.fail(
      "position callbacks ran as #{order()}"
    )
  end
end

s.on_position(synchronous=true, position=1., check)
clock.assign_new(sync="none", [s])
output.dummy(fallible=true, s)
