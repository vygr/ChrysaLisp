# Telemetry

The `Telemetry` application watches the training of Drive's drivers as it
goes on somewhere on the mesh. It is in the Science category of the
Launcher.

The training is a run, headless, a task on any node of any machine. It
declares itself as `*Telemetry` and says each thing that happens,
`lib/task/watch.inc`. There is one training at a time, which Drive and
Telemetry both start, stop and watch, whoever started it. Telemetry looks
for it every three seconds and joins it. One that joins late is told all
that was said before, then the rest as it comes, so the panel is the same
whenever it is opened, and as many panels as like may watch the training.

* The record button starts the training, if none is going, on a node of
  the mesh that shows no desktop; the square asks the training to stop,
  whoever started it, which it does at once, its drivers as at its last
  round.
* The tab shown is kept as it closes, `telemetry.tre` in the user's home,
  and shown again as it opens.

## The race

A race said as it is run is shown as a timing screen:

* The circuit's name, a lap's length, the laps, the race's clock and the
  leader's lap.
* A button for each car, filled with its colour, the leader's first; the
  car looked at is marked by its name. Pressing one, or a row of the
  tower, looks at that car. A run joined starts on the car the race says,
  the player's of a game.
* The tower: each car by its place, its lap, its gap to the leader, its
  last and best lap, the race's fastest in purple, its speed and how many
  times it has touched another car. At the end, the result.
* The car looked at: its place, lap, speed, gap, last and best, how far it
  has gone and its touches, its laps, and traces of its last minute: its
  speed, braking marked red, the lane and pace its driver asks for, and
  where it is across the road.
* The map: the circuit's plan as the race sends it, `lib/race/plan.inc`,
  each car a dot of its colour eased between the race's frames, the car
  looked at larger and ringed white. It is the same plan, drawn by the same
  code, as Drive's map in its corner.

## The training

A training run, Drive's drivers, `apps/demos/drive/train.lisp`, is shown on
its own tab:

* The mean of each candidate's races a step, a line each, and each race
  of the step being run a dot as its answer lands, the lower the time the
  higher; a step's progress, and how many races a second.
* The gain of each candidate on the rule each time they are measured.
* A row each candidate: its shape of network, its noise and rate, its steps
  learnt, its times and gain, and whether it is in, the best, copied from
  another, or given up.
* The best network, drawn by `lib/nn/view.inc`.

## Colour

Every candidate and car is shown in its own colour, the colour of its car,
wherever it is: its row, its line and dots, its button, its dot on the
map. A colour too dark to read on the dark panel is lightened as a line or
text, keeping its hue; black is shown white as a line or text, and as a
shape is black with a white rim, as Drive shows the user's car.

## Implementation

* `app.lisp`: the window, its two tabs, and what each thing said does to
  them. A frame of a race comes four times a second; what it changes is
  drawn a few times a second, never at each message.
* `draw.inc`: the charts, lines of `lib/motion`, eased as points come.
* `race.inc`: the map, two canvases, the plan drawn once a race and the
  cars over it, and the traces.
* A resize is drawn when its size has held for a moment, the new pictures
  made whole before they replace the old, so nothing is ever shown blank.

What a run says, and how to make one, is `lib/task/watch.inc`; the plan of
a circuit, `lib/race/plan.inc`. Their reference is
[`watch.md`](../lisp/watch.md) and [`plan.md`](../lisp/plan.md).
