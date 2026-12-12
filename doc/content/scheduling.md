# Scheduling Tasks in Liquidsoap

Liquidsoap includes a lightweight scheduler that lets you run code at specific times or on a recurring basis.
This is useful for automating things like playing a file every hour, announcing the top of the hour, or triggering a command at a specific time.

Scheduling in Liquidsoap works through **threads** — simple tasks that run in the background without interrupting your media streams.
These threads are managed by the scheduler and executed as needed. They’re not operating system threads, just scheduled functions.

There are five main APIs available for scheduling:

- `thread.run` – run a task on a regular interval
- `thread.when` – run a task when a time-based condition becomes true
- `cron.add` / `cron.remove` – schedule tasks using familiar cron syntax
- `thread.task` – run a task each time it is woken up
- `thread.run.recurrent` – an advanced interface for custom scheduling

This page walks you through the first three, with examples to get you started.

If you are looking for a more in-depth example of how to use the scheduler, you can refer to our blog post [Precise scheduling of tracks](https://www.liquidsoap.info/blog/2023-03-25-precise-scheduling-of-tracks/).

## `thread.run`: Simple Repeating Tasks

Use `thread.run` when you want to run a task repeatedly every N seconds. This is the most straightforward scheduling method.

### Example: Log a message every 10 minutes

```{.liquidsoap include="scheduling_simple.liq"}

```

This task will run every 600 seconds (10 minutes), logging a message.

You can schedule any function here — such as sending metadata, modifying a source, or queueing a track.

### Example: Play a file every hour

```{.liquidsoap include="scheduling_queue.liq" from="BEGIN" to="END"}

```

In this case, we assume that `request_queue` is a `request.queue` source used elsewhere in your script.

## `thread.when`: Run at a Specific Time

To schedule a task at a specific time, use `thread.when`. It takes a [time predicate](./language.md#time-predicates) — a Liquidsoap-specific language construct that returns `true` when the current time matches the given interval or time.

### Example: Run a task at 9:00 AM

```{.liquidsoap include="scheduling_9am.liq"}

```

The function runs every time the predicate becomes `true` after having been `false`. Here, this happens at the start of the 9th hour of the morning (hours are in 24h format).

You can refer to the `thread.when` and `predicate.activates` documentation for more details about the implementation.

### Example: Queue a track at midnight

```{.liquidsoap include="scheduling_queue_midnight.liq" from="BEGIN" to="END"}

```

## `cron.add` and `cron.remove`: Cron-style Scheduling

If you’re used to cron syntax, you can use `cron.add` to schedule tasks using a familiar string format.

```{.liquidsoap include="cron_add.liq"}

```

This example runs the task every day at 12:00 PM.

If needed, `cron.add` returns a unique identifier for the task, which you can use to remove it later:

```{.liquidsoap include="cron_id.liq"}

```

### Explicit IDs

You can also pass an explicit ID:

```{.liquidsoap include="cron_id_arg.liq"}

```

If the ID is already registered, Liquidsoap will raise an error. This is useful for keeping track of scheduled tasks in complex scripts using meaningful IDs.

### Removing a Cron Task

To remove a task, use `cron.remove` with its ID:

```{.liquidsoap include="cron_remove.liq"}

```

### Cron Syntax Recap

Cron strings follow the standard format:

```
minute hour day-of-month month day-of-week
```

Examples:

- `"0 0 * * *"` – every day at midnight
- `"*/5 * * * *"` – every 5 minutes
- `"15 14 * * 1-5"` – weekdays at 2:15 PM

The implementation also supports the following shorthands: `@annually`, `@yearly`, `@daily`, `@hourly`, `@monthly` and `@weekly`.

## Sharing state between tasks

Tasks run at the same time, on several cores, and alongside the stream itself. A reference is safe to share between them: every single read or write is indivisible. What is not indivisible is a group of them, and that is where a script that worked on one core starts to misbehave.

Take a "now playing" line kept in two references. A metadata callback writes the title, then the artist. A task that reads both can run between those two writes and print the new title with the previous artist.

The simplest fix is to not have two references: keep one holding a record, so the update and the read are each a single operation.

```{.liquidsoap include="atomic-record.liq"}

```

When the values do have to live apart, group the writes with `atomic`, and group the reads the same way. `atomic` only holds back other atomic sections: a reader that does not use it still sees the writes one at a time.

```{.liquidsoap include="atomic-now-playing.liq"}

```

The other common case is something that must happen once, say connecting to a service the first time any task needs it. Reading a flag and then setting it is two operations, so two tasks can both find it unset. `exchange` sets a reference and returns what it replaced as one step. If the others must find the work done rather than merely claimed, put the work itself inside the section.

```{.liquidsoap include="atomic-once.liq"}

```

By default, every atomic section in the process shares one lock. That is the safe choice: two sections can never interleave, whatever they touch. The cost is that unrelated sections wait for each other, so a slow section somewhere holds back every other one. When some state is only ever touched by its own few sections, give it a lock of its own with `atomic.lock()` and pass it to every section that guards it. Sections on different locks run alongside each other.

```{.liquidsoap include="atomic-lock.liq"}

```

Every section guarding a piece of state must use the same lock: a section on another lock, or on the default one, is not held back.

A few rules keep sections cheap and safe:

- A section is indivisible, not transactional. If the function raises, the changes it already made stand.
- Keep sections short and never wait on another task inside one: the task you wait for may be waiting to enter a section. A section on a lock of its own only holds back the sections on that lock.
- Do not call source methods inside a section.
- `atomic(fast=true, f)` makes waiting tasks spin instead of sleeping. Use it for a section that only touches a few references. It is wasteful for anything longer.

## `thread.task`: Work Done on Demand

`thread.task` creates a task that sleeps until it is woken up. Calling its `wake_up` method runs the function in the background and returns at once.

Use it for slow work triggered by the stream, such as publishing the current track over HTTP. The callback stays fast, and the task does the work:

```{.liquidsoap include="thread-task.liq"}

```

- The function never runs twice at the same time. A `wake_up` received during a run makes it run once more when it returns, so the task always ends on the latest state.
- Several `wake_up` received during a run count as one. Record what there is to do in a reference and have the function read it, rather than expecting one run per call.
- An error goes to `on_error` when given, otherwise to the handlers registered with `thread.on_error`. Either way, the task keeps answering `wake_up`.
- A task holds system resources until its `stop` method is called. Create it once at the top of the script, not inside a callback.
- To also run it on a timer, call `wake_up` from `thread.run`.

## Advanced: `thread.run.recurrent`

For more complex scheduling needs, advanced users may use `thread.run.recurrent`. It allows full control over how a task is rescheduled after each execution, making it possible to implement dynamic or irregular schedules.

Most users won’t need this API, but it’s available if `thread.run` or `cron.add` don’t fit your needs.
