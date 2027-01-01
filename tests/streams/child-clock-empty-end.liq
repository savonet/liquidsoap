%include "../test.liq"

# A file of a whole number of frames only ends when it is read once more, which
# brings nothing. Operators reading it through a child clock pass that end on
# instead of delivering an empty segment, a failure with
# `settings.source.strict`.

settings.frame.duration := 0.02

operators =
  [
    fun (s) -> accelerate(ratio=1., randomize=0., s),
    fun (s) -> stretch(ratio=1., s),
    fun (s) -> blank.eat(s)
  ]

%ifdef soundtouch
operators = [...operators, fun (s) -> soundtouch(s)]
%endif

stopped = ref(0)

def check(operator) =
  s = operator(once(single("synth:shape=sine,duration=4.")))
  clock.create(sync="none").unify(s.clock)
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    fun () ->
      begin
        count =
          atomic(
            {
              begin
                stopped := stopped() + 1
                stopped()
              end
            }
          )
        if count == list.length(operators) then test.pass() end
      end
  )
end

list.iter(check, operators)
