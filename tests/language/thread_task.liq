%include "../test.liq"

def wait_for(~what, condition) =
  deadline = time() + 10.
  while not condition() and time() < deadline do thread.pause(0.05)  end
  if
    not condition()
  then
    test.fail(
      "timed out waiting for #{what}"
    )
  end
end

# Created at load time, before the scheduler starts.
early_runs = ref(0)
early = thread.task({early_runs := early_runs() + 1})

def wakes_up() =
  test.equal(early_runs(), 0)
  early.wake_up()
  wait_for(
    what="the first run",
    {early_runs() == 1}
  )
  early.wake_up()
  wait_for(
    what="the second run",
    {early_runs() == 2}
  )
end

def never_runs_twice_at_once() =
  runs = ref(0)
  running = ref(0)
  overlapped = ref(false)
  release = ref(false)

  def slow() =
    atomic(
      {
        running := running() + 1
        if running() > 1 then overlapped := true end
      }
    )
    wait_for(
      what="the release of a slow run",
      release
    )
    atomic(
      {
        running := running() - 1
        runs := runs() + 1
      }
    )
  end

  task = thread.task(slow)
  task.wake_up()
  wait_for(
    what="the slow run to start",
    {running() == 1}
  )
  for _ = 1 to 5 do task.wake_up()  end
  release := true
  wait_for(
    what="the follow-up run",
    {runs() == 2}
  )
  thread.pause(0.5)
  if
    runs() != 2
  then
    test.fail(
      "wake-ups during a run gave #{runs()} runs, expected 2"
    )
  end
  if
    overlapped()
  then
    test.fail(
      "two runs overlapped"
    )
  end
end

def survives_error_with_callback() =
  runs = ref(0)
  errors = ref([])

  def failing() =
    runs := runs() + 1
    if
      runs() == 1
    then
      error.raise(
        error.invalid,
        "first run"
      )
    end
  end

  task =
    thread.task(
      on_error=fun (err) -> errors := [...errors(), error.message(err)],
      failing
    )
  task.wake_up()
  wait_for(what="on_error", {errors() != []})
  test.equal(
    errors(),
    [
      "first run"
    ]
  )
  task.wake_up()
  wait_for(
    what="a run after an error",
    {runs() == 2}
  )
end

def survives_error_in_callback() =
  runs = ref(0)

  def failing() =
    runs := runs() + 1
    error.raise(error.invalid, "run")
  end

  task =
    thread.task(
      on_error=fun (_) -> error.raise(error.invalid, "on_error"),
      failing
    )
  task.wake_up()
  wait_for(
    what="the failing run",
    {runs() == 1}
  )
  task.wake_up()
  wait_for(
    what="a run after on_error raised",
    {runs() == 2}
  )
end

def survives_error_without_callback() =
  runs = ref(0)
  handled = ref("")
  thread.on_error(
    error.not_found,
    fun (~backtrace:_, err) -> handled := error.message(err)
  )

  def failing() =
    runs := runs() + 1
    if
      runs() == 1
    then
      error.raise(
        error.not_found,
        "no callback"
      )
    end
  end

  task = thread.task(failing)
  task.wake_up()
  wait_for(what="thread.on_error", {handled() != ""})
  test.equal(
    handled(),
    "no callback"
  )
  task.wake_up()
  wait_for(
    what="a run after an unhandled error",
    {runs() == 2}
  )
end

def stops() =
  runs = ref(0)
  task = thread.task({runs := runs() + 1})
  task.wake_up()
  wait_for(
    what="the run before stop",
    {runs() == 1}
  )
  task.stop()
  task.stop()
  task.wake_up()
  thread.pause(0.5)
  if
    runs() != 1
  then
    test.fail(
      "a stopped task ran: #{runs()} runs"
    )
  end
end

def stops_with_pending_wake_ups() =
  started = ref(false)
  release = ref(false)

  def blocked() =
    started := true
    wait_for(
      what="the release of a blocked run",
      release
    )
  end

  task = thread.task(blocked)
  task.wake_up()
  wait_for(
    what="the blocked run to start",
    started
  )
  for _ = 1 to 100000 do task.wake_up()  end
  task.stop()
  task.stop()
  task.wake_up()
  release := true
end

def f() =
  wakes_up()
  never_runs_twice_at_once()
  survives_error_with_callback()
  survives_error_in_callback()
  survives_error_without_callback()
  stops()
  stops_with_pending_wake_ups()
  test.pass()
end

test.check(f)
