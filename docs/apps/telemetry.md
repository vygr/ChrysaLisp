# Telemetry

The `Telemetry` application watches a run going on somewhere on the mesh,
as a pit's monitor: a training, of Drive's drivers, of the crew of Robots or of
the bot of Worlds, or a Drive, what its
game shows. It is in the Science category of the Launcher.

A run declares itself as `*Telemetry` and says each thing that happens,
`lib/task/watch.inc`: the training, headless, a task on any node of any
machine, one at a time, which Telemetry starts and stops, whoever
started it; and each Drive, "Drive race (user)", its user's name,
a second of the same user's "Drive race (user 2)", its race against
the best drivers, or in its live mode the training's race it plays.
Telemetry looks for the runs every three seconds. All it shows is in one row of
tabs, each demo with its own and each session with its own: Drive training and
Drivers, Robots training and Robots, Worlds training, always there, and then
a tab for each game that runs, anywhere. The
start, stop and clear buttons are of the demo whose tab is shown. As it opens it
shows the training that is going, if one
is, else the first race's; then a tab each Drive that
runs, named as it says, made as it comes, a Stack's
`:add_tab`. Every Drive is heard at once, each tab's race its own, only
the one shown drawn. Each race has a code, its game's session, random
bytes of `lib/crypto/random.inc`, and its number in it. A Drive that
goes leaves its tab, "ended", its race all as it was heard, its traces
too, till it is let go of or this Telemetry is closed: no race is kept in
`telemetry.tre`, so a Telemetry opened again has no ended tabs. A game
seen again, its race's code a tab's that ended, takes that tab's place,
the game telling all it said again. On an ended tab the third button lets
the race go, `:remove_tab`. The one race page is put in
the tab shown, and that Drive heard. One that joins late is told all that
was said before, then the rest as it comes, so the panel is the same
whenever it is opened, and as many panels as like may watch one run.

* The record button starts the training of the tab's demo, if it is not going, on a node of
  this machine that shows no desktop, and watches it as it comes; the square
  asks the training to stop, whoever started it, which it does at once,
  what it learnt kept; the third asks the training to clear
  its history, which it does, and every panel watching it clears its
  charts, the drivers and their networks left.

* A record of each training is kept here too, `telemetry.tre` in the user's
  home, `record.inc`: its drivers, their last networks, the best, and its history,
  the last 16 steps and measures, `(watch-trim)`, as the training keeps it. It is
  shown in the training's tab, going or not, and a training joined tells it all
  again.
  Where the window was and how big is kept with it, and the app opens so
  again, never smaller than it needs, nor dragged smaller. One Telemetry a
  system, `@Telemetry`, as only it writes the file.

## The drivers

The Drivers tab is where the user keeps the roster their Drive races,
`drivers.tre`, as many drivers as the user keeps, the first eight
racing, the rest waiting, dim, up and down moving them in and out: Drive's
grid is the roster's first eight, a car each in its order, its first on pole, its last your
car, at the back, the eye behind it seeing them all, driven by it in auto
and by you in its place when you drive, so a roster of three races three
cars, one at least, Drive's own car's, as a game with
none is no game. On the left the roster, up and down order it, and to
bench moves the one picked onto the bench, the user's own of it, to
roster bringing it back as any other. Each row has a chip of its
driver's colour, its own wherever it is, the roster, the race or the
bench: the roster's are kept as they race, as Drive gives them,
`apps/demos/drive/livery.inc`, the last driver's own first, it drives
your car, then each before it its own, one taken already the first free,
and one added keeps its own unless the roster has it.

On the right the bench, every driver offered: the user's own, this system's
training's latest, `trained.tre`, then every other Telemetry's on the
mesh, its roster and its training's, each named by its user and system.
Each driver is known by its hash, of its shape, layers and
weights, whoever has it and by whatever id: one the roster has is not
offered, one offered twice is shown once, and one taken off the roster
is offered again. To roster copies the one picked to the roster's
end, a fresh id of the roster's and who it came from, while the roster
has room. Delete keeps the driver's hash and it is never offered again, by
anyone, one of the bench let go of. After to roster, to bench or delete the row picked
stays where it is, the next driver come up into it, or the last if the
list is shorter now, so a batch moves one click after another. The bench and the hashes deleted are
the user's own, kept in `telemetry.tre` with the rest of the app's
record. The training only offers, it never writes the roster.

Each Telemetry, one a system, declares `*Telemetry_peer`, and asks each
other one for what it offers every ten seconds, by a fresh mailbox, a
driver added by a mailbox of its own, waited on five seconds; one gone or
silent two rounds is taken off, so nothing waits on a peer gone or cut
off. One session a system joins the mesh, the first started.

## The brains of Robots

The Robots tab is the same for the crew of Robots, `brains.inc`. On the left your
squad, the brain each of those in it has in the game, `apps/demos/robots/nets/`; on the
right the bench, every other there is to be had: the best your training has of each,
`cache/robots/new/`, and your own, a file each in `robots_brains/` of the user's home.
Each says how many turns it learnt for, what it was worth in its exams, of a hundred,
and who it is from, where that is known. A brain is of one body and goes to that one
alone.

Only those in the squad play, as only those on Drive's roster race: a race has them on
its grid, and the two teams of a battle are picked from them, wrapping round, so a squad
of one is a battle of that one against itself. To bench takes the one picked out of the
squad, its row is bare and its brain is on the bench; the last there is stays. To squad
puts the one picked in the squad and the brain that was there on the bench, so none is
lost, and best to squad does so for each of the squad that has a better one waiting.
Delete deletes the one picked, its file. Who is in the squad is `squad.tre` of the same
folder, `(brains-fielded)`. Robots reads the brains as it starts, and who is in the squad
at each new course or battle ground.

## The race

A race said as it is run is shown as a timing screen:

* The circuit's name, a lap's length, the laps, the race's clock, the
  leader's lap and the race's time of day, Drive's day as a clock,
  `lib/gpu/day.inc`'s `(day-clock)`: day 07:00 to 19:00, dusk, night, dawn.

* A button for each car, filled with its colour, the leader's first; the
  car looked at is marked by its name. Pressing one, or a row of the
  tower, looks at that car. A run joined starts on the car the race says,
  the player's of a game.

* The tower: each car by its place, places gained or lost since it was
  first heard, its lap, its interval to the car ahead and gap to the
  leader, its three sectors of the lap, the best of all purple and its own
  best green, its last and best lap, the race's fastest in purple, its
  speed and how many times it has touched another car. At the end, the
  result. Drive times each lap line to line, never from the grid, and each
  third of a lap, and keeps them till its next race, so a Telemetry opened
  in the middle of a race has every lap and sector so far.

* A race of Robots has how whole each is, its falls and the drones it brought down
  in the place of the sectors, all that is counted of the one looked at beside its
  laps, and the drones on the map, small and red.

* Two charts under the map, a line each car, the car looked at bright,
  the rest faint: its gap to the leader as it crossed the line, and its lap
  times, the last 16 laps, the lower the better, at the top.

* At the window's foot the race's lap, leader, fastest lap and touches,
  and the bar how far round its lap the car looked at is.

* The car looked at: its place, lap, speed, gap, last and best, how far it
  has gone and its touches, its laps, and traces of its last minute: its
  speed, braking marked red, the lane and foot its driver asks for, the
  foot 1 all the way on the throttle, -1 on the brake, 0 off both, and
  where it is across the road.

* The map: the circuit's plan as the race sends it, `lib/nav/race_plan.inc`,
  each car a dot of its colour eased between the race's frames, the car
  looked at larger and ringed white. It is the same plan, drawn by the same
  code, as Drive's map in its corner.

## The training

A training run, Drive's drivers, `apps/demos/drive/train.lisp`, is shown on
its own tab:

* Each candidate's mean place in its races a step, a line each, 1 to 8,
  the lower the higher, as like from step to step whatever the circuits;
  the step being raced its line drawn on to its places so far, moving as
  each race lands; the last 16 steps. Sixteen drivers share the eight
  colours, so two charts to one scale, one of each colour on each: a
  driver dropped ends its line, faint, and the one that takes its colour
  goes on from it on the same chart.

* Each round's test of the best eight against those published, the new
  mean time a race less the published's, the lower the higher: below
  nought, better, and published.

* The step's races as they land, a tile each in the tried driver's colour,
  the brighter the higher it placed; the step's progress, and how many
  races a second.

* A row each candidate: its shape of network, its steps learnt, its times
  and gain, and whether it is in, the best, copied from another, or given
  up.

* The network of the driver pressed, else the best, every layer a column
  of its units, its outputs named lane, foot and value, the strongest
  weights into each unit, blue adding, red taking away, `lib/nn/view.inc`,
  drawn again each step as it learns.

The training of the crew of Robots, `apps/demos/robots/train.lisp`, is shown on the
Robots training tab: of each of the twelve how many of a hundred pieces it did
not clear, a step, half of them on each of two charts; at each exam, every nine
minutes or so, how many of its hundred it did; and the network of the one pressed.
It is started and stopped here, and goes on from where it was.

The training of the bot of Worlds, `apps/demos/worlds/train.lisp`, is run by
hand, and shown on the Worlds training tab: of each
of its networks how many of a hundred drills it does not win, a round, how
the best does against the bot with no network, and the networks. A run says
in its `:start` what its numbers are, and may say there what its charts are
called, `:step_title` and `:measure_title`, what a step is made of, `:things`,
what its networks' outputs are, `:outs`, and that the measures of each are to be
drawn, `:each`.

## Colour

Every candidate and car is shown in its own colour, the colour of its car,
wherever it is: its row, its line and dots, its button, its dot on the
map. A colour too dark to read on the dark panel is lightened as a line or
text, keeping its hue; black is shown white as a line or text, and as a
shape is black with a white rim, as Drive shows the user's car.

## Implementation

* `app.lisp`: one Telemetry a system, `@Telemetry`, as only it writes its
  record; `app_impl.lisp` the app: the window, its tabs, and what each thing said does to
  them. A frame of a race comes four times a second; what it changes is
  drawn a few times a second, never at each message.

* `draw.inc`: the charts, lines of `lib/motion`, eased as points come.

* `race.inc`: the map, two canvases, the plan drawn once a race and the
  cars over it, and the traces.

* A resize is drawn when its size has held for a moment, the new pictures
  made whole before they replace the old, so nothing is ever shown blank.

What a run says, and how to make one, is `lib/task/watch.inc`; the plan of
a circuit, `lib/nav/race_plan.inc`. Their reference is
[`watch.md`](../lisp/watch.md) and [`plan.md`](../lisp/plan.md).
