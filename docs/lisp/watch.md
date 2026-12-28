# Watch

`lib/task/watch.inc` lets a run that has no window be watched as it goes,
from any machine of the mesh: a training, a race, a long job. The run says
what happens; any that watch hear it. The Telemetry app,
`apps/science/telemetry/`, is one that watches.

```vdu
(import "lib/task/watch.inc")
(defq watch (watch-open "My run"))
(watch-say watch (list :start "My run" ...))
(watch-say watch (list :step 0 ...))
```

## A run

* `(watch-open name) -> watch`: the run declared as the service
  `*Telemetry`, its info its name, so every node of the mesh sees it. A
  name has no comma: a service's entry is `name,mailbox,system,info`, and
  a comma in the info is read as a fifth field, by the Services app too.

* `(watch-say watch thing)`: a thing said, a list headed by a keyword, the
  kind of thing it is, as a tree, `lib/collections/tree.inc`. It goes to
  each that watches, and is kept, so one that comes late is told all that
  was said before. Of the kinds in `+watch_last` only the last is kept,
  and those of `+watch_until`, `(kind until)`, are kept only till a thing
  of the other kind is said: a step's races, many a second, till the next
  step starts, so one that joins in the middle of a step has all of it.

* `(watch-poll watch)`: those that have come to watch since told all, now.
  `(watch-say)` does it first; a run quiet for long calls it now and then,
  so one that joins is not left waiting.

## Another voice

A run of more than one task speaks with more than one voice. Another task
makes a voice, and gives its mailbox to the run; the run sends it each
that watches and each that comes to.

Drive's training, `apps/demos/drive/train.lisp`, says its steps and its
measures; each Drive says what its game shows, its race, by
`apps/demos/drive/cast.inc`.

## One that watches

* `(watch-runs) -> ((name mbox) ...)`: each run there is to watch.

* `(watch-join run mbox)`: told all a run says, to a mailbox. Sent again
  every `+watch_renew`, 5 s, while it watches, a lease: a run lets go of
  one it has not heard from in `+watch_lease`, 15 s, so one that died or
  was cut off is said no more to; leaving only shortens that.

* `(watch-reader)` and `(watch-read reader msg) -> (bundle things)`: what
  comes to the mailbox, read in the order the run said it. Mail does not
  keep one message's place behind another's, so a run numbers each thing
  it says, and the bundle a watcher is sent first, all said before, says
  the number of the next. A thing that comes early is held till those
  before it have come, one the bundle had is let go of. `bundle` is `:t`
  when the message was the bundle, the time for a watcher to let go of
  what it showed of the run before. Nothing waits for ever: a gap in the
  numbers waited on `+watch_gap`, three seconds, the thing in it lost to
  a node gone or the mesh split, is given up and those after it read.

* `(watch-stalled? reader)`: no bundle come, though things have, the
  oldest `+watch_gap` ago: the bundle lost, and the run, which counts the
  watcher in already, never sends another. The watcher lets its mailbox
  and reader go and joins again with fresh ones, so the run sends all
  again. Telemetry looks at each of its readers so every three seconds.

* `(watch-heard text) -> thing`: a thing's text as the thing.

* `(watch-ask run thing)`: a run asked a thing, a tree, `(:stop)` say. A
  run hears what it has been asked by `(watch-asked watch)`, and does as
  it does; a run asked to stop stops.

* `(watch-stop name)`: every run of a name asked to stop, `(:stop)`,
  whoever started it.

* `(watch-start task name)`: the run of a task started, on a node of the
  mesh that shows no desktop, unless a run of its name is going.

* `(watch-trim history) -> history`: a training's history, the things of
  `+watch_history` it said, only the last `+watch_steps` of its steps, and of its
  measures, tests and publishings as many, and its last joins and drops. A training
  keeps its own by it, and one that watches the record it keeps.

* `(watch-mine what) -> watch`: a run of the user's declared, named by what it is and
  who they are, "Drive race (Guest)", a second of theirs numbered.

* `(watch-alone name) -> :nil | watch`: a run of which there is one at a
  time declared, unless one of its name is going; of two started at once
  the one whose mailbox comes first goes on. Drive's training is so,
  whoever starts it.

* `(watch-leave run mbox)`: the run told to say no more to a mailbox; one
  that stops watching, or watches another run, says so, so nothing piles
  up unread. A run hears it as it hears one join, its mailbox with a byte
  more.

What a run says is read by those that watch with any fields after the ones
they know taken and left, so a run that says more does not stop one that
reads less.

## A race said

`apps/demos/drive/cast.inc` says a race as it is run: its start, with its
circuit's plan and the car to look at first, a frame of every car a quarter
second apart, and its finish, a race of no laps going on with none. Drive's
drivers trained say theirs by it, and Drive its own.

`apps/demos/robots/cast.inc` says Robots' races so. A race that is not of cars has
its terms at the end of its start, `lib/nav/race_records.inc`: what its racers have of
their own, `:own`, shown in the place of a car's sectors, each racer's a list at the
end of it; what their traces are called, `:traces` and `:marks`; and the least these
are drawn to, `:kmh` and `:off`. A frame may end with what is on the course and not
in the race, drones say, each `(x z argb)`.

## What is said

What each kind means is the run's. The kinds Drive's training and race say,
and Telemetry shows, are listed at the top of `lib/task/watch.inc`: a run's
candidates, steps and measures, and a race's start, with the circuit's
plan, `lib/nav/race_plan.inc`, its frames, a quarter second apart, and its
result.
