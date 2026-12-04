%include "../test.liq"

log_path = file.temp("gh5764", ".log")
log.file.path := log_path
log.file := true

def log_has(s) =
  log.flush()
  string.contains(substring=s, file.contents(log_path))
end

def wait_for(~label, pred) =
  deadline = time() + 10.
  def rec loop() =
    if
      pred()
    then
      true
    elsif
      time() > deadline
    then
      test.fail(
        "timed out waiting for #{label}"
      )
      false
    else
      thread.pause(0.1)
      loop()
    end
  end

  loop()
end

def f() =
  s =
    input.external.rawaudio(
      id="gh5764_input",
      restart=false,
      restart_on_error=false,
      "exit 75"
    )

  next = ref(null)
  d =
    source.dynamic(
      init=s,
      fun () ->
        begin
          n = next()
          next := null
          n
        end
    )

  output.dummy(fallible=true, d)

  shut_down = ref(false)
  s.on_shutdown(synchronous=true, fun () -> shut_down := true)

  def check() =
    if
      wait_for(
        label="process exit",
        fun () ->
          log_has(
            "Process exited with code 75"
          )
      )
    then
      next := blank()
      if
        wait_for(
          label="input shutdown",
          fun () -> shut_down()
        )
      then
        if
          log_has("Process_handler.Finished")
        then
          test.fail(
            "killing an exited process raised Finished"
          )
        else
          test.pass()
        end
      end
    end
  end

  thread.run(check)
end

test.check(f)
