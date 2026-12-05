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
  and those of `+watch_passing`, said many times a second, are not kept.
* `(watch-poll watch)`: those that have come to watch since told all, now.
  `(watch-say)` does it first; a run quiet for long calls it now and then,
  so one that joins is not left waiting.

## Another voice

A run of more than one task speaks with more than one voice. Another task
makes a voice, and gives its mailbox to the run; the run sends it each
that watches and each that comes to.

* `(watch-voice) -> voice`: a voice, not declared; `(elem-get voice 1)`
  its mailbox. It is said with by `(watch-say)` and `(watch-poll)` as a
  run is.
* `(watch-relay watch mbox)`: a voice's mailbox, told of each that
  watches the run.

Drive's training, `apps/demos/drive/train.lisp`, says its steps and its
measures; its race, `train_live.lisp`, a child, says the race with a
voice of its own.

## One that watches

* `(watch-runs) -> ((name mbox) ...)`: each run there is to watch.
* `(watch-join run mbox)`: told all a run says, to a mailbox.
* `(watch-heard msg) -> thing`: what was said, as it was said.
* `(watch-ask run thing)`: a run asked a thing, a tree, `(:stop)` say. A
  run hears what it has been asked by `(watch-asked watch)`, and does as
  it does; a run asked to stop stops.
* `(watch-stop name)`: every run of a name asked to stop, `(:stop)`,
  whoever started it.
* `(watch-start task name)`: the run of a task started, on a node of the
  mesh that shows no desktop, unless a run of its name is going.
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

## What is said

What each kind means is the run's. The kinds Drive's training and race say,
and Telemetry shows, are listed at the top of `lib/task/watch.inc`: a run's
candidates, steps and measures, and a race's start, with the circuit's
plan, `lib/race/plan.inc`, its frames, a quarter second apart, and its
result.
