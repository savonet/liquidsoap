# Source contract (Part A)

What every source MUST provide its readers. It applies to all sources, not
only to the users of the [frame-assembly seam](frame-assembly.md): one
operator that breaks it between two selectors breaks them both. The
principles it serves are [principles.md](../../../spec/principles.md).

## 1. Streaming cycle

A tick of the clock is made of one or more **streaming cycles**. The first
always runs. Another runs, inside the same tick, each time an output's frame
stopped short of full at a `track end` or a `pause`
([§1b](#1b-delivery)): the sources close the cycle they were in and the
outputs read again, until every frame is full or nothing more comes.

**A cycle is static.** Once a cycle has started, what a source answers does
not change until the cycle is over:

- its readiness: every probe of the cycle gets the same answer;
- the segment it delivers: produced once, the same for every reader;
- its sync source, and the reason its segment ended;
- for a selector: the snapshot of its predicates and its decision.

Each of these is computed at its first read in the cycle and held until the
cycle closes. A source MUST NOT recompute one inside a cycle, whatever
happens meanwhile: a script callback, another thread, a reader that comes
late.

**Only the streaming thread opens a cycle**, by probing or requesting. A
caller elsewhere is given what was last settled
([§11](#11-concurrency)).

**Ready means delivering now.** A source that answers ready at the start of
a cycle MUST deliver when it is read in that cycle, at once. Delivering is
at least one sample, or an empty segment that asks to be read again
([§1b](#1b-delivery)):

- it MUST NOT wait: not for I/O, not for another thread, not for time to
  pass, not for a source that is late. A source that has nothing now answers
  not ready, and is asked again in the next cycle;
- it MUST NOT answer ready on the strength of something it has not checked.
  An operator that is ready because a child is reads that child, or one it
  has probed in this cycle;
- producing is fast: the work of a cycle is bounded and does not depend on
  how long the source was left unread.

Two cases are not exceptions but the rule applied:

- **A blocking sync source** (a sound card, a network input that paces its
  clock) waits inside its read for its data to arrive: that wait is its
  pacing ([pacing.md §2](../../clock/spec/pacing.md#2-sync-source)), not a
  delay of the stream. It is bounded by the source's own timeout, past which
  it delivers what it has and states why its segment ended. When that is
  nothing, its empty segment ends `late`: a fault of its device, on which a
  fallible output stops.
- **An infallible source** answers ready on the strength of its promise. If
  it then has nothing to deliver, the promise is broken: it raises
  ([faults.md §3](../../../spec/faults.md#3-source-faults-reach-the-script)).

So nothing in a cycle is waited for. "Kept", "passed over" and "not ready"
in this specification always describe what a source answers at the start of
a cycle, never a pause inside one.

**Between two cycles of a tick** a source MAY answer differently: this is
where what follows a track end is decided.

**A source's data belongs to the tick, not to the cycle.** What a source
produces in a tick fills at most one frame and stays available until the tick
is over ([§1b](#1b-delivery)). A source whose data for the tick reaches the
end of the frame produces nothing more in that tick: a later cycle reads from
what it already has. Only a source whose data for the tick stopped short, at
a `track end` or a `pause`, produces more in a later cycle, up to the end of
the frame. So a source produces less than two frames of data per tick: one
frame of new data at most, after what it held from the previous tick.

A cycle that brings an output no sample is followed by another only when it
stated a `track end` or a `pause`, and a bounded number of times in a row.

Sources created during a cycle close it after their reader. Nothing may
depend on a child closing its cycle before its parent.

## 1b. Delivery

A source delivers at most one **segment** per streaming cycle. A segment is
produced when a reader **requests** it, which is reading the source in that
cycle, and holds the most the source can produce, up to the end of the
frame. What an output gathers over the cycles of a tick is its **frame**: at
most one frame size per output and per tick.

**Positions.** Every request is made at a **position**: where, in the frame
it is gathering, the output the request comes from is. Before reading its
source, an output tells its clock its position; every source read on its
behalf in that cycle is read at that position. A source places its data for
the tick in the frame: its first segment of the tick starts at the position
of the request that produced it, and each later one where the previous one
stopped. A source whose segment starts with data it held reads its own
sources at the position where what it produces lands, past what it held, and
puts the position back after. Script callbacks run while it produces read any
source at that position too. A source shared by a reader of this one and a
direct reader then sits at two positions in one tick: such sharing is out of
step by what the source held, whatever position it is read at. A request at a
position the source's data for the tick already covers is served from that
data, from that position; nothing is produced again. So readers of one
source, in one cycle or in several, get the same data at the same positions,
and none takes data another one will not see. A request before the start of
the source's data for the tick gets that data from its start.

Reason: sources read at the request's position while their data lands later
place it ahead of the frame; the next request, made where the held and
produced data actually ends, finds them out of step and gets nothing from
them.

Each reader takes what fits in the frame it is gathering and reports how
much it used ([§5](#5-consumption)).

Each segment ends for one stated reason:

| Reason      | Meaning                                                                                      |
| ----------- | -------------------------------------------------------------------------------------------- |
| `full`      | The frame size is reached.                                                                   |
| `track end` | The source's current track ends here. What follows, now or later, begins a new track.        |
| `pause`     | The track goes on, but the source must be asked again before it produces more in this cycle. |
| `late`      | The source has nothing more for now. Its track has not ended.                                |

When a track ends exactly where the frame gets full, the reason is
`track end`.

- A segment MUST hold at least one sample, with two exceptions that ask to
  be read again. A segment ending `track end` MAY be empty: the source finds
  a boundary only by producing ([§2](#2-probes)). A segment ending `pause`
  MAY be empty where an operator relays the stop of a source it reads, which
  it cannot read past. An empty segment ending `late` is a broken promise
  ([§1](#1-streaming-cycle)), outside a blocking sync source past its
  timeout and a cycle its clock stops in: what is read after the stop is not
  ready.
  Reason: an empty segment that does not ask to be read again is, for the
  output, the end of the stream. A fallible output stops there.
- An operator that changes what it reads inside a request reads it for that
  request: what it read before the change, for what it read then, does not
  back its answer.
  Reason: a transition that gives way to the track it fades in may have used
  everything read of that track, and the track then delivers only by
  reading its child now.
- A source MUST end its segment wherever going on would make it decide
  something: choose a source, run script code, count a play, fire a track
  event. It MUST NOT make that decision before a reader requests the next
  segment.
- A segment is produced once. Every reader of the source sees the same data at
  the same positions; a later reader gets segments already produced without
  anything running again.
- **Requesting is taking.** A reader MUST NOT request a segment to find out
  whether data exists; that is what probes are for ([§2](#2-probes)). A source
  MAY treat a request as the statement that its data is being played.
- **No reading ahead.** An operator MUST NOT request from a child a segment
  that its own reader has not requested from it. An operator's segment ends
  wherever a segment of the child it relays ends, with the same reason, unless
  the operator's own contract says otherwise.
- An operator that combines the fields of several sources (the muxer) has
  the track of the source its track marks come from: where that source's
  segment ends `track end` at the end of the combined segment, the
  operator's ends `track end`. Otherwise it ends `pause` when one of its
  sources stopped.
  Reason: a reader that buffers ahead finds the end of a track only where it
  is stated; a `pause` on an empty segment leaves it with nothing to deliver
  and no boundary to act on.
- An operator that buffers its child, or reads it through a child clock, is
  that child's consumer: the child's commitments are made relative to what the
  operator takes, not to what the output plays.

Rationale: a frame generated whole crosses the source's own track boundary
before anyone took it. Every choice made past the boundary is then a
commitment to a track nobody heard, and the reader that leaves at the boundary
cannot undo it.

## 2. Probes

A **probe** asks a source what it could deliver in this cycle. It answers
one of:

| Answer      | Meaning                                 |
| ----------- | --------------------------------------- |
| `nothing`   | No data now.                            |
| `more`      | Data that continues the current track.  |
| `new track` | Data whose first sample begins a track. |

- A probe MUST have no effect that a reader, a script callback, a policy or
  the output can observe. Any number of probes in a cycle MUST leave the
  source as zero probes would. The one exception is stated in
  [dynamic.md §3](../../operators/spec/switch/dynamic.md#3-designation).
- The answer MUST NOT change within a cycle
  ([§1](#1-streaming-cycle)).
- A source that answered `more` or `new track` MUST deliver at least one
  sample to the next request at that position, of the kind it announced.
- A source MUST answer `nothing` before its clock has started and while it is
  not awake.
- A source is **ready** when its probe does not answer `nothing`.
- A probe MAY come from any thread. Only one made on the streaming thread
  opens the source's cycle. Any other gets the answer of the last cycle, at
  once, and changes nothing: `nothing` when there was none yet.
  Cycles are short, so that answer is current for any source its clock
  animates, active ones such as network inputs included, read or not. A
  source that nothing animates keeps its last one.
  Reason: a cycle opened outside the streaming thread races with the running
  tick, which finds the source not ready and stops the output.

A source that cannot tell `more` from `new track` before producing MAY
answer `more` and then start a track. Its reader takes nothing of that
segment, states the boundary with an empty segment ending `track end`, and
reads the track in the next cycle.

A reader therefore learns of every boundary before it takes data past it:
from the reason of the previous segment, or from the probe.

## 3. Tracks

- A **track mark** states the logical start of a unit of content. It sits on
  a delivered sample, never beyond the data.
- A source SHOULD mark the first sample of every track it produces, the first
  of its stream included. Data that no mark precedes is **lead-in**: it
  belongs to no announced track.
- A mark MUST only sit on the first sample of a segment, and only where a
  boundary was announced: after a `track end`, after a `new track` probe
  answer, or at the start of the stream.
- A frame MAY hold any number of track boundaries. No reader MAY assume a
  bound.
- An operator MUST pass the marks and the metadata of the content it relays
  unchanged, at their positions, unless its own contract states a change. It
  MUST NOT add a mark to filler it inserts (silence, padding).

## 4. Metadata

- Metadata belongs to a position. It travels with the sample it was produced
  on.
- A source's **last metadata** is the metadata it delivered since the start
  of its current track. It MUST be cleared when that track ends and when it is
  aborted ([§6](#6-abort)). An operator's last metadata is that of what it
  relays.
- A source can be asked to **insert** metadata on the next sample it
  delivers. Metadata already present on that sample wins, key by key.
- A source that produces whether or not it is read MUST NOT lose, when it is
  first read, the track start and the metadata of what it then delivers.

## 5. Consumption

- A reader reports how much of each segment it used. For a source, the
  furthest position used by any reader in the tick wins.
- When the tick is over, what was produced and not used stays with the
  source that produced it, belongs to its current track, and is delivered
  first at the next request. A source holding such data is ready.
- For every source and every tick: samples produced equal samples used plus
  samples held. Nothing is dropped at a segment end and nothing is delivered
  twice. A reader that uses the shortest of several sources loses nothing of
  the others.
- Held data is discarded only by an abort ([§6](#6-abort)) or when the source
  goes down.
- A source that is not read MUST hold a bounded amount of data.

## 6. Abort

**Abort track** tells a source that its current track is over.

1. The track ends at what was already used. Data of that track produced and
   not used, held or not, MUST be discarded.
2. The last metadata is cleared.
3. The source is at a boundary: the next data it delivers begins a new track,
   and its probe answers `new track` or `nothing`.

- An operator MUST apply the abort to its own state and forward it to the
  sources it currently reads.
- **An abort is requested, then carried out.** A request (a script's
  `skip`, an output's `skip` command, a profile's `on_leave`) may come from
  any thread and from a callback of a running cycle. It changes nothing by
  itself. The streaming thread carries it out when the running cycle of the
  source's clock is over, or when the source's next cycle opens if that
  comes first: always before the first probe of that next cycle.
- Until then the source is unchanged: what it delivers in the running cycle,
  its remaining time and its last metadata are those of the track being
  aborted.
- Requests made before the abort is carried out amount to one abort.
- With no clock running there is no cycle to wait for: the abort is carried
  out at once.
- Once carried out, an abort is forwarded by each operator at once
  (the first rule above). An operator that aborts a child on its own does so
  at once as well.
- A source that was aborted MUST NOT play, on its return, anything of the
  aborted track.

## 7. Lifecycle

- A consumer **wakes** a source and gets an activation; it **releases** the
  source with that activation, exactly once. A source is up while it has at
  least one activation. An activation collected without being released puts
  the source to sleep as a safety net, and is logged: it is a bug in the
  consumer.
- A source MUST be woken before it is first probed.
- A source wakes up at once or fails with an error, which reaches its
  consumer and fails the script unless the script catches it. Before the
  error leaves, the source goes back to sleep: what its wake-up acquired is
  released, and a later wake tries again from the start, failing again while
  the cause remains. Its release handlers MUST therefore tolerate a wake-up
  that stopped partway.

  Reason: a script that catches the error, for instance around
  `source.dynamic`'s `prepare`, would otherwise keep what the failed wake-up
  acquired, and its next attempt would get a source that never started,
  with no error.

- A source built at run time is in a clock of its own until it is unified
  with its reader's. Whoever wakes it unifies it first.
- An operator MUST NOT depend on being read to leave a state that holds back
  another reader: a selector left unread while a child is still leaving
  gives up the leaving child on its own next read, whoever reads it.
- **Exhausted.** A source MAY declare that it will never deliver again: a
  finite source at its end, a source that never produces. Exhaustion is
  declared by the source, never deduced by a reader from `nothing` or `late`.
  An operator is exhausted when it can never deliver again whatever its
  children do. An exhausted source answers `nothing` to every probe.

## 8. Other calls

- **Remaining**: time left in the current track, or unknown.
- **Effective source**: the single source an operator currently reads, or
  itself.
- **Sync source**: by the rule of the clock specification
  ([pacing §3](../../clock/spec/pacing.md#3-finding-the-sync-source)): that
  of the data its reader is about to pull.

## 9. No inference

A source MUST NOT derive any state from whether, when or how often it was
probed, requested or ticked: not from a gap in ticks, not from a segment that
was produced and not used, not from a probe that no request followed. Every
change of state has a named cause: a request, a reported use, an abort, a
track end, a wake or a release.

A clock that ticks a source without anything reading it changes nothing in
that source's selection, counters or track state.

## 10. Callbacks

- **Registration.** Every callback is registered by a method of the source,
  `s.on_<event>(synchronous=b, fn)`, which returns a value whose `release()`
  unregisters `fn`; a second `release()` does nothing.
  `synchronous=true` means during this streaming cycle: `fn` runs in the
  thread that fires the event, before the source goes on with it, and MUST
  be short, since the streaming path waits for it. A synchronous handler
  that has to wait for the stream, such as a seek on a source that has not
  produced yet, parks: the cycle goes on producing its data, and the rest of
  the handler runs once what it waits for is done, as a threaded task. It is
  synchronous with the cycle, after its data is prepared, not with the
  event. `synchronous=false` queues `fn` on the scheduler's threaded queue.
- **Seek** from a script or a server command never changes what a source
  delivers in the running cycle, nor holds that cycle up. On the streaming
  thread it is carried out at once when the source has produced in the cycle,
  or no cycle is running it. Otherwise the streaming thread carries it out
  once the source has produced, or when the cycle closes, the caller waiting
  for it. With the clock stopped it is carried out at once.
  Code on the streaming path that cannot park, such as a transition, gets 0
  and nothing is seeked: a track meant to start at a position is cued
  (`liq_cue_in`), not seeked by the operator composing it.
- **Order.** For each event the source's own reaction completes first, then
  the callbacks run in registration order.
- **A handler that raises** is logged at `severe` with its backtrace and the
  callback's name, and the source goes on as if it had returned. It MUST NOT
  prevent the other handlers, nor end anything the source would otherwise
  keep ([faults.md §0](../../../spec/faults.md#0-the-rule)). An operator
  that gives a raise a meaning (a refused handshake) states it in its
  document.
- Callbacks a script function registers while an operator runs it, on the
  sources that function can reach, are collected and released with what the
  operator built from that call.
- Track and metadata callbacks of a source fire when the segment holding the
  mark or the metadata is produced, which only a request causes.
- For one boundary, the end-of-track notifications of every level fire before
  the new-track notifications of any level; within each kind, the wrapped
  source's fire before those of the operator wrapping it. The order is the
  same for a natural end and for an abort.
- A callback that, while a segment is being produced, reads the source being
  produced gets what was produced so far and returns. It MUST NOT start
  another production.

## 11. Concurrency

Threads, atomic sections and shared state follow
[concurrency.md](../../../spec/concurrency.md); faults follow
[faults.md](../../../spec/faults.md). What is particular to sources:

- **A source knows who is asking.** Anyone MAY call its methods at any time;
  the method, not its caller, tells the streaming thread from the others:

  | Asked for                                | Outside the streaming thread                             |
  | ---------------------------------------- | -------------------------------------------------------- |
  | ready                                    | The answer of the last cycle ([§2](#2-probes)).          |
  | sync source                              | The last one settled.                                    |
  | remaining, effective source, composition | Computed from the answers above: no child opens a cycle. |
  | seek, abort                              | A request ([§10](#10-callbacks), [§6](#6-abort)).        |
  | generating a frame (`generate_frame()`)  | Nothing is generated, and it is logged.                  |

  The streaming thread of a source is the one running a tick of its clock, or
  of a clock above it. Another clock's animator is not: a predicate reading a
  source of another clock is an outside caller.
  Reason: an operator computing its remaining time asked its children whether
  they were ready, which opened their cycle from a script's thread. A rule
  left to each caller is broken by the first one that forgets it.

- **The cycle is kept lean.** A cycle is a short protected step: an observer
  outside it reads the last settled answer, which is mostly right, and may be
  one cycle old. A source that nothing animates is expected to stay as it was
  last.
  - A new method a script can call returns a settled value. Reading one MUST NOT
    queue work for the streaming thread, nor refresh the answer.
  - Going through the streaming thread is for what acts on the stream: seek and
    abort. Adding a case needs a stated reason.
  - A script that must decide on a current answer, once, about a source nothing
    reads asks for it from a synchronous callback. An icecast mount does so for
    its fallback.

  Reason: machinery that keeps every outside answer exact runs in the cycle
  itself, for callers that rarely need it, and each addition is one more thing
  that can stop a stream.

- A condition the seam cannot serve on a fallible stream ends the frame and
  is logged ([frame-assembly.md §7](frame-assembly.md#7-bounds)).
- A ready source that delivers an empty segment ending `late`
  ([§1b](#1b-delivery)) is logged at `severe` where it produced it, unless
  it reads a sync source, whose device may fail. With
  `settings.source.strict`, set by the test suite, the process exits with
  an error instead, whatever exit a script asks for later.
- **An infallible source that fails its contract is a failure, not a
  glitch.** A source declared infallible that leaves an output's frame short
  MUST fail the cycle, loudly, through the clock's source error rule: an
  assertion at the output. It is the backstop for a broken promise no source
  reported itself
  ([faults.md §3](../../../spec/faults.md#3-source-faults-reach-the-script)).
