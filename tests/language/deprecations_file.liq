%include "../test.liq"
%include "../../doc/content/liq/deprecations.liq"

started = ref(false)
stopped = ref(false)

o =
  output.dummy(
    on_start=fun () -> started := true,
    on_stop=fun () -> stopped := true,
    sine()
  )

def wait_for(name, flag) =
  def rec wait(n) =
    if
      not flag()
    then
      if
        n == 0
      then
        test.fail(
          "#{name} callback never ran"
        )
      end
      thread.pause(0.1)
      wait(n - 1)
    end
  end
  wait(100)
end

def check() =
  test.equal(
    quote(
      "a b"
    ),
    string.quote(
      "a b"
    )
  )
  test.equal(
    get_process_output(
      "echo foo"
    ),
    "foo\n"
  )
  wait_for("on_start", started)
  o.stop()
  wait_for("on_stop", stopped)
  test.pass()
end

test.check(check)
