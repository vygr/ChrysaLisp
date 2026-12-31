# Drive

`Drive`, in the demos, is a ride round race circuits through a land that is
built as it comes into view. Any name makes a circuit, and a name always
makes the same circuit, every time and on every machine. The land round the
circuit, its woods and the horizon are built in chunks by a farm of child
tasks as they come into view. Drive plays the user's Jukebox favourites in
the background.

Each circuit has its land, its woods, a day and a night, and a field of
cars. The user's car is driven by an autopilot or by hand, with the mouse.
The eye, the camera, rides behind the user's car and above it.

This document has five parts. What is in it describes what the user sees
and hears, and Using it the controls. How it is made lists the source files
and the libraries they use. The last two parts walk through the
implementation step by step, each in the order the code takes and with the
reason for that order: How the world is built, in order, from the seed to a
finished chunk of land, and How a frame is drawn, in order, from what the
view wants to the picture on the screen.

## What is in it

### The circuits

* A circuit is a closed road laid along one smooth line: a loop, a figure
  of eight, a knot that crosses itself two or three times in a line across
  its middle, or a ring that goes twice round a middle and crosses itself
  three or five times round it, over and under. It may be flat or hilly,
  flowing or tight, and all of it comes from the name's seed.

* The track is made first and the land is fitted to it afterwards. The
  track's height is its own: waves taken from the seed, the longest
  highest, by the square of their length, so that the long climbs carry it,
  rising and falling the circuit's hills times +profile_rise, 8, before
  they are made less. The height is kept to the circuit's grade, with no
  crest or dip sharper than 600 m round, and its climbs reach some 20 to
  60 m.

* Where the track crosses itself, the two roads are moved together or apart
  until each crossing is just clear: 7.5 m, or 10.5 m over a tunnel. All the
  crossings are found once. A circuit whose bumps would then be too steep
  or too sharp has its waves made a fifth smaller, again and again, until
  they are not.

* The road leans into its bends, a few of them by a lean of their own,
  between a little the other way and all of it, most of them nearer all,
  as a bend off camber is hidden from the driver coming to it. It is 16 to
  20 m wide, the twistier the circuit the narrower, some eight to ten cars'
  widths, wider than F1's 12 to 15 m, which is too tight to drive with a
  mouse.

* A pick of the seed that turns back on itself, a kink, is never used, and
  no bend is tighter than 15 m round. Where the spline puts all of a
  hairpin's turn at its control point, a corner a few metres round, the
  stretch round it is eased until the turn is spread along it, so the
  hairpin stays a hairpin and the cars drive round it rather than pivot.

### The road and what stands by it

* The road has white lines along its edges and red and white kerbs where it
  bends, standing a little proud and rising at each end. A chequered start
  line has the grid behind it, with a chequered bar ahead of each car's
  slot. Gravel traps lie outside the sharp bends, easing in and out,
  deepest where a car that runs wide would go; each ends short of any
  bridge and is never on a deck. The track is always a solid: the road, a
  flat concrete edge 3 m out each side, its sides and its underside.

* Barriers of red and white concrete stand behind each gravel trap, outside
  the kerbed bends and along both sides of the start. Two that come close
  are joined, and every run slopes down to the track at each end, never
  ending square. On a bridge the barriers run on into its parapets as one
  wall. A trap's barrier stands straight at the trap's full width, from
  before the trap rises to after it is down, with the gravel tapering in
  inside it, the land level out to it and its stand behind it.

* Stands are built either side of the start, of the road under each
  crossing and of each bridge, and outside each tunnel mouth. Each has five
  steps rising away from the road with the crowd on them, and solid end
  walls sloping from front to back. A stand is built only where the road's
  edge is built, off any bridge and out of any tunnel, with the land level
  for a berm past its ends. Aisles of black rubber treads run up the middle
  and at both ends, a thin white strip over each aisle step's edge against
  wear.

* At a crossing, the road over crosses on a bridge: a girder on columns
  set wider the more acute the crossing. Walls beside the road under meet
  the deck's underside exactly and end square under its sides, with a
  corner on the side's line and the deck overhanging the rest, never the
  wall standing out past it. Where the seed picks it and the crossing is
  near square, the road under runs through a short tunnel instead, and the
  road over is on a deck sitting on the tunnel's tube.

* Bridges and tunnels also stand along the way, up to two of each, placed
  by the seed clear of the crossings, the start, the traps and each other.
  A bridge is a concrete girder on columns, its parapets on the barriers'
  line. A tunnel is a tube, an upturned U level across with the road as its
  floor, a red and white band round its arch, a walkway each side, lit warm
  by lamps along its roof. At each end a solid block of concrete stands
  round the bore, with a wing wall each side of it in the plane of the
  block's face, and the land is cut along that face; The cut along a
  portal's face, below, says how.

* Every built thing is a closed solid of its own, wound the right way,
  made with the kit of `lib/mesh/`: a section swept along the track with
  its ends capped, or a column. The solids are the track's bed with its
  kerbs and gravel, each barrier run, each wall under a crossing, a
  bridge's deck, edging and columns, a tunnel's tube, floor and portal
  blocks, a portal's wing walls, and each stand's runs of seats, its aisles
  and its end walls. A bridge or a tunnel is a base fitted to the track
  with its edging, the barrier's own piece, laid on it: along a deck's
  edge, or round a portal's arch, its red and white blocks the barriers'
  length. Each solid is made only by the piece of the road that holds its
  samples, and its edges are the track's own points, never a straight line
  across a banked road.

### The land, the woods and the horizon

* The land is fitted to the finished track, with one height for each place
  whatever the level of detail it is drawn at. It is level with the track
  under it and for a 6 m berm beside it, then a cutting's slope or a bank's
  runs out to where it meets the natural land. Where two roads' land
  meets there is no step, and where they have no room between them the
  lower ceiling wins. A cutting's top is eased onto the land over a
  shoulder, so its edge is a curve the land's grid follows, not a line the
  grid steps along. Under a bridge's deck the land leaves room under its
  girder; over a tunnel it is the tunnel's earth, kept over the roof and
  banked down each side; behind a wall by the road under a crossing it is
  the road over's bank. Beyond the track lie rolling hills, ridges in the
  hilly circuits, and hills rising far off to the horizon. The land, below,
  says how it is made.

* The grass is colour alone: a green wandering to a meadow's over tens of
  metres, patches a few metres across a little yellower or bluer, lighter
  or darker, their edges wandering, and soft clumps near the eye, each
  gone while it is still a pixel or two across, as seen low it would
  streak. Where the land is steep it is rock, its edge ragged, grey to
  warm, in bands up its face, with blocks near the eye that turn it. The
  gravel traps go from light and dry to grey and packed, in mounds,
  rippled near the eye, their stones and grit filtered along the way they
  are seen, with earth at their edge.

* The tarmac has a grain of stones near the eye that fades as a pixel grows
  as wide as a stone, judged by how far off and how slant it is seen, so
  none of it shimmers, and a sheen towards the sun.

* The woods are conifers, flat topped pines, broadleaves, birches, poplars
  and bushes, thick where the woods are and few in the open, and kept off
  the road. Each kind has its own green and its own bark, each tree a
  little off it and a bush more, a few broadleaves copper and birches gold,
  and each tree its own height and width, its own turn, and a lean, more downhill on a
  slope. Every tree of a kind and level in a chunk is an instance of the
  one mesh, drawn together, (definstance). Past the nearer woods the land
  takes the colour of the woods where they are thick. The trees morph
  between their three levels of detail, as the land does, each crown
  brought to the coarser one's shape before they change places, each by
  its own distance, out to some 1.7 km.

* Past the trees the land is eased flat, at the track's mean height, and
  the sky has the rest: a line of far trees on the horizon, their crowns
  rolling noise, and hills behind it, each its green into the haze,
  `lib/gpu/shaders/day_sky.shader`, so the land seems to go on to the haze
  over no more than a band of the sky.

### Light, shade and detail

* The day brings the sun, dusk, a night of stars with a full moon opposite
  the sun, and dawn, eight times slower than Flight's, so a lap is in much
  the same light. By night two headlight beams light the road ahead.

* Shade from the sun comes from the sun's shadow map: one map of the world
  ahead of the eye, 610 m across, drawn from the sun, all one way,
  recording how far the nearest thing is, of the land, the road and the
  trees, `lib/gpu/sun.inc`. Each face is lit by as much of the sun as
  reaches it there: a tree's shade, a bridge's, a hill's, a crown's own. A
  face looks the map up where it was drawn, not as brought to the next
  coarser level, and a little out from itself, so it is not in its own
  shade. When the GPU draws the frames the map is a pass of the frame,
  drawn and kept on the GPU with nothing read back; when the nodes draw
  them, the nodes draw the map too. It is drawn again as the eye goes on
  90 m, as the view turns 30 degrees, or as the sun turns; The passes,
  below, gives the details.

* The cars have a shadow map of their own, `near.shader`, 40 m across
  ahead of the eye at 2 cm a pixel, drawn each frame as they move when the
  GPU draws the frames. Each car shades the road, the other cars and
  itself as sharply as it is drawn, and the hills and the trees shade it
  through the sun's shadow map. The cars' map is lit from the direction the
  sun's shadow map was drawn from, not the sun's direction now, so a car
  that is still has a still shade; one turned with the sun each frame
  shimmered at its edge.

* The car nearest the eye, yours as the eye follows it, has a finer map
  still, 8 m across at 4 mm a pixel, as tight round it as it can be: the
  most the car is across as the sun sees it, with room for the edge where
  one map eases into the other. Its shade on the road falls behind it as
  the sun sees it, so the box holds that too, whatever the sun's height.
  It moves with the car, not a pixel at a time, so the car is still in it
  and the steps along its shade's edge do not crawl. At 2 cm a pixel a low
  sun stretched each step some ten centimetres along the paint, ragged
  and shimmering on a light car, where the same steps on the road read as
  its grain. A place in the fine map's box is shaded by it, a place past
  it by the cars' map, the two eased over the box's last tenth.

* When the GPU draws the frames, all of the picture is smoothed, not only
  the edges of things: edges, grain, glints and shade. A frame is the mean
  of two, three or four sub-frames, `lib/gpu/sub_frames.inc`, shared by
  Flight, Space and Water, and the line of status says how many: AA 4,
  AA 3, AA 2 or AA off. Smoothing, the sub-frames, below, says how.

* How much is drawn fits the machine. A ladder of rungs, (Detail) of
  `lib/gpu/detail.inc`, steps down as the frames go slow and up as they go
  fast, trading the sub-frames, the grain and sheen of the road, the
  clumps of the grass, the sun's shadow map, how far the trees are drawn
  and how soon a chunk splits. Four sub-frames go first, then three; two
  are kept while the grain and dapple are halved and the sheen goes; then
  one, with the grain and dapple after it; and the sun's shade, the cars'
  with it, is kept to the last. Drive keeps to 55 to 60 frames a second,
  near the 60 the GUI shows, giving up detail to do so. The ladder of
  detail, below, lists the rungs.

### The cars

* The grid is the user's roster, Telemetry's Drivers tab, in its order,
  its first on pole, up to seven other cars in front of the user's car,
  the user's car last, so the eye behind it sees them all, in auto driven
  by the roster's last driver. Each car wears its driver's own colour,
  the one Telemetry shows it in, the user's car too in auto; driven by
  hand it is black, the user's; a colour taken already, the first free.
  The colours and that rule are `livery.inc`, which Telemetry shares.
  A side of the road to each row, each column in the
  middle of its half of the road, so a field starts across the width of
  the track and no car starts touching another. Every car is driven by a
  network, its driver, as the user drives in point: where across the road
  it keeps, and where its one foot is, on the throttle or the brake,
  nothing else; there is no rule
  that drives a car. A driver sees the road itself, how sharp it bends
  and how far it has turned at 10, 20, 40, 80, 160, 320 and 480 m ahead,
  as one who has learnt the circuit knows its next bends, and the two cars
  nearest ahead of it and behind; never a line it is given, its line its
  own to find. It is kept off the car in front by a gap of its own plus a
  time's worth of its speed, the gap breathing in and out at its own pace,
  and never closes faster than it could brake from. A driver of an older
  kind, that does not see as a driver now sees, or a car with none, sits
  still on the grid.

* The other cars race the user's car, each driven by its driver as the
  user drives this one, by its wheel and its foot, nothing braking it
  behind another: cars are solid, and one run into another's back is
  bounced off it, slower than it by as much as it was closing; side by
  side they close no faster than the gap left to a car's width and a
  little room allows, and one into another past a little give is pushed
  off by as much as it is in, no faster than 1.2 m/s, so the two drive
  apart, never deeper than 1.5 m.

* Each car points the way it goes, its way and where it goes as one, so
  it never slides sideways, and is banked with the road and sits on it.
  Its wheel turns it, as manual below has it; past 3 g across, 30 m/s²,
  its tyres scrub its speed, at most 8 m/s² of it, so a car too fast for
  a bend loses more than braking for it would have. The road is read off
  a Catmull-Rom curve through its samples, so nothing turns in a step at
  each one, and a car goes round as far as its speed takes it, measured
  along the road, so it does not surge to and fro.

* Each car is a driverless F1 car, `car.inc`: a lofted body and sidepods,
  a canopy of dark glass and an airbox behind it, a floor, a front wing of
  four swept vanes, a rear wing and their endplates, a stripe and bands of
  the second colour, and close to, mirrors, a camera, louvres, an exhaust,
  strips of light down the rear endplates, and the wishbones and push rods,
  each inner end on the body's surface where it is, as near its height as
  the body there reaches, so none ends in the air over the nose. Its paint is a
  metallic under a clear coat, with the sky and the sun's glint in it and
  flakes near the eye, its second colour the same; the carbon is dark, the
  tyres matt black rubber with a yellow band, and the wheels' ten spokes, in
  pairs, polished alloy, the brake's disc behind them. The
  body and each wheel are a mesh at three levels of detail, and each car is
  an instance of them, (definstance). The wheels turn as far as the car
  rolls, and the front ones steer with the line's bend, shown at three
  times the true angle, which would be too small to see.

* Every car has an engine and eight gears as an F1 car's, a long first and
  the rest close, changed for it in no time, as F1's are: its power at its
  revs, of its power curve, most near 88% of its limit and none past it,
  pulls it as hard as its tyres let, and the air's drag holds it at its
  top speed, near 342 km/h: 100 km/h in 2.0 s, 200 in 4.1 and 300 in 8.1
  flat out. Every car's gearbox is the one semi-automatic box, so every
  driver, the user and the networks, races with the same: on the throttle
  it changes up at revs the higher the further the throttle is down, from
  55% of the limit to the limit itself flat out, so the revs build, and
  kicks down where the gear below would be under 90% of that; braking it
  changes down sooner the harder the brake, the gear below at 75% of its
  limit to 95% at full, for its engine's braking; rolling, off both, it
  changes down at 75%. Off the throttle its engine brakes it, harder the
  higher its revs; flat out from its top speed the brakes bring it to 50
  km/h in 2.1 s.

* The user's car is driven in one of two ways:

  * By the autopilot, the roster's last driver, as the other cars are.

  * Manual, by hand: the car has two settings, its steering wheel and its
    foot, and the hand sets them, `(race-wheel)` of `race.inc` driving it
    by them. The wheel turns the car as a car's does: straight in the
    middle, the road bending under it, and turned, it turns as sharply as
    the wheel is turned, on full lock a 5 m radius standing, less lock the
    faster it goes, half at 90 km/h, a twelfth at 300, as a car's steering
    is at speed; and only as far as it rolls, none standing still. Its
    tyres hold at any speed, so it never slides. The red and white kerb is
    free to use; the grey past it slows it while it is on it, as treacle
    would, never at once, and a barrier 0.8 m into the grey holds it there,
    inside every tunnel's walls and bridge's parapet, its way into it eased
    round to run along it. Off the throttle it coasts, losing a tenth of
    the air's and the road's drag and no engine braking. It is the car the
    drivers trained drive.

* The line is the one the road holds that bends the most evenly, as K1999
  finds it: out wide into a bend, in at its tightest and out wide again, a
  hairpin as wide as the road goes, and the middle of the road where
  nothing bends. No driver is given it; each finds its own.

* The car's sound follows its engine: its gear and revs as its gearbox changes
  them, in the autopilot and point the race's, every car's, and driven by hand
  the car's own, each change a blip of the pitch, the revs rising to a higher
  top in each higher gear. The engine, a `Loop` of `lib/media/loop.inc`, is the
  recording of a race car played at the pitch of its revs, with what is too high
  to play at that pitch filtered out, louder and echoing in a tunnel. A sound at
  a place, a spot, fades with the distance to it and moves from side to side as
  the eye goes by, and every spot is quieter while the eye is in a tunnel. The
  crowd on each stand, each side of the road its own, cheers as the car comes to
  it, a spot at the stand's middle; the longer the stand, the longer its cheer,
  the long stands by the start line the longest.

## Using it

* The toolbar holds the circuit's name, any name, Enter to make it and
  drive it by the autopilot, whatever way of driving was chosen,
  "boring" the first time; the ride held still or let go on, Esc too, and a
  second after it is held it stops drawing, till what is seen is changed; who drives,
  the autopilot, manual, or the drivers trained, watched live; and
  the song before, play or pause, and
  the song after, of the user's Jukebox favourites, the song's name shown
  at the end of the line of status. Entering the name of the circuit the
  car is on again takes it back to the grid.

* In manual, the mouse is the wheel and the foot, set straight from where
  the pointer is over the bottom half of the picture: across it the
  wheel, straight in the middle, a little either side of it still, gentle
  near it and firmer out from it, full lock at the picture's edges; up and
  down it the foot, a flat bottomed U, coasting in a band an eighth of the
  picture's height across the half's middle, the throttle above it to all
  at the picture's middle, the brake below it to all at its bottom. Over
  the top half, or left alone, both stay where they were. A panel in the
  top left, as the map is in the top right, shows the wheel turned as far
  as it is, its lock at the car's speed, and the foot, a bar green up for
  the throttle and red down for the brake. The mouse's buttons do
  nothing; keys and buttons were tried for the pedals and the wheel and
  are gone, as nothing pressed is a pressure.

* In every way of driving but watching, the user drives against the best
  drivers trained, as `drivers.tre` keeps them, best first: this car in
  the autopilot by the best, each other car by the next. They are read
  again at each grid, so a training that goes on is the competition as it
  learns, but nothing these races do changes them.

* What the game shows is a run to watch, `lib/task/watch.inc`, "Drive
  race (user)", for the Telemetry app on any machine of the mesh, a pit's
  monitor: the user's race against the best drivers, `cast.inc`, a race of
  no laps, or in live mode the race it plays, said as it plays.

* Watching the drivers trained, live, the app plays the race the training
  kept, `race.lz4` beside `drivers.tre`, the best driver's race of its last
  round, at the rate it was raced, and again after a rest, round and
  round; a training going writes a new one each round, taken up at the
  start of the next play, never cutting one short.
  The app needs nothing of the training as it runs, only the file: the
  race's circuit, its name in the toolbar's field,
  the app goes to as it begins, and each car is where the race's frames
  say, eased between them, in its driver's colour. The eye rides behind
  the car that won it, the race read whole as it is kept, its finish
  known before it is played. Holding the ride only quiets it; the
  race goes on. Another way of driving leaves the run and takes the race
  over where it is: the car the eye rides behind is this car, in its
  colour, each other car going on from where it was, the training not
  touched. Watching is a view only and starts nothing: a training is
  started and stopped from the Telemetry app. The app never opens
  watching.

* The map in the top right shows the plan of the circuit, `plan.inc`:
  the gravel, the road, its bridges edged red, its tunnels dim and
  dashed, the kerbs and the start in red; the user's car as a black dot
  with the way it looks, and each other car as a dot of its paint; it is a
  third of the picture's height, `lib/nav/race_map.inc`. The plan is data drawn by
  `lib/nav/race_plan.inc`, and the Telemetry app draws the same plan of a race
  it watches.

* The slider under the toolbar is the time of day.

* The window's max and min buttons give a size up or down of three, 640
  by 480, 1024 by 768 and 1280 by 960, the one it was left at kept; one
  the screen has no room for made smaller, its shape kept, and fitted
  again as the GUI is resized, `(view-room)`.

The circuit's name, where round it the car is and whether it is held there,
who drives, the size, the music and the time of day are kept in the user's
`drive.tre`, so a place held is there again to look at.

## How it is made

Drive's sources are in `apps/demos/drive/`:

* `circuit.inc`: a circuit of a seed, `(circuit-make seed)`, and the seed
  of a name, `(circuit-seed name)`: its kind and picks; its plan, a closed
  curve of `lib/math/curve.inc`, its bends no tighter than 15 m,
  `(curve-round)`; its height, a profile of `lib/math/profile.inc`; and
  its own parts: the bank, the kerbs, chevron places, gravel traps,
  straights, bridges and tunnels.

* `chunk.inc` and `child.lisp`: a chunk of land at a level of detail,
  fitted to the track, with its trees, or a piece of the track with all its
  furniture, `(chunk-swept)`, each a closed solid of `lib/mesh/sweep.inc`;
  and the child of a `Jobs` farm that makes one, kept,
  `lib/files/cache.inc`, as each kind of tree's mesh is at each level, so
  each is made the once. How the world is built, in order, below, gives
  how and in what order.

* `kinds.inc`: the names of the parts of a car, of what a face of the road is
  of and of the kinds of tree, imported by the Lisp that gives them to a
  vertex and by the shaders that ask for them.

* `trees.inc`: the kinds of tree, fields made into meshes by `(Mesh-iso)`,
  each kind's mesh at each level made once; a chunk gives the places of its
  trees, each an instance. A new kind is its field, parts/, its name in
  `+tree` of `kinds.inc`, and a line in each table by kind, there, in `chunk.inc` and in
  `tree_lit.shader`.

* `car.inc`: the car's meshes, its body and its wheels, of the shapes of
  `lib/mesh/solid.inc` and `lib/mesh/member.inc`, made from tables of
  its shape.

* `line.inc`: the line round a circuit, its speed plan, and how hard a car
  pulls away at a speed, `(car-pull)`, the same for every car.

* `line.shader`: a pass of the car's line round the circuit, moving each
  place across the road until the line bends there as the mean of the
  bends either side, Remi Coulom's K1999, a kernel run on the CPU.

* `land.shader`: the land's height and its woods, shared by the shaders and
  called from Lisp, `(shader-vp-func)`.

* `look.shader`: how a face is lit, by the day and by the headlights, and
  the haze, for the shaders of the land, the road and the trees.

* The shaders of the things drawn, a pair for each kind, `land_`, `road_`,
  `tree_` and `car_`, each a `_vertex` and a `_lit`; and a `_sun` vertex
  shader of each for the sun's shadow map, the cars' for theirs, with
  `lib/gpu/shaders/sun_depth.shader`.

* `near.shader`: the cars' shadow maps read, each by
  `lib/gpu/shaders/sun_map.shader`, as the sun's is, four pixels round a
  place, the fine map in its box and the cars' map past it, `(cars-reach)`.

The day, the sky and the moon are the library's, as Flight's are:
`lib/gpu/day.inc`, `lib/gpu/shaders/day_sky.shader`, and for the moon
`lib/gpu/shaders/moon_vertex.shader`, `moon_lit.shader` and its map,
`lib/gpu/data/moon.cpm`.

The land is a tree of chunks, each 32 cells across, 128 m at the finest and
each level up twice as big and as coarse, out to the horizon. Each chunk is
made by the farm from the circuit's seed and its place alone, so any child
makes it the same, and only the chunks and road pieces whose bounds are in
view are drawn, `lib/math/view.inc`. Levels of detail and One child per
job, below, say how the tree is drawn without holes or pops and how the
farm hands out the work; the farm itself is `docs/ai_digest/render_farm.md`.

## How the world is built, in order

Each step reads only what the steps before it made, and the land comes last.
The track decides everything; the land is the filler between what is built
and decides nothing. Every result is a function of the circuit's seed and
the place alone, so any child on any machine makes the same thing, in any
order, as often as it is asked.

```image
docs/diagrams/drive_build.cwb
```

Why the world is built this way is set out in
`docs/ai_digest/land_and_structure.md`. The library calls named here are
described in `docs/lisp/mesh.md` and `docs/lisp/curve.md`.

### The circuit, `circuit.inc`

The circuit comes first, because everything else is measured along it,
sample by sample.

1. The seed is the name in lower case, its CRC-32, (circuit-seed). Every
   pick after it is of the seed, (iso-picks), so "round the bend" is the
   same circuit everywhere.

2. The plan is made with `lib/math/curve.inc`: control points round a
   loop, a knot or a ring, (curve-controls); a centripetal Catmull-Rom
   spline made dense, (curve-dense); samples every 2 m or a little less,
   (curve-resample); each hairpin's turn spread so no bend is under 15 m
   round, (curve-round); and the way along and the sharpness at each
   sample, smoothed, (curve-ways). The plan is then judged: no kink,
   (curve-smooth?); the crossings its kind should have, each steep enough
   to bridge, (curve-crosses); and no two parts near each other that do not
   cross, (curve-clear?). A plan that fails is made again from the next
   picks, a knot stepping down a lobe.

3. Each crossing is given its kind, (circuit-cross-kinds): a bridge, or a
   bridge over a short tunnel where the seed picks it and the crossing is
   near square.

4. The height is the track's own, (profile-make) of
   `lib/math/profile.inc`: waves along it within its grade and with no
   crest or dip sharper than 600 m round; then the bumps that make the
   road over clear the road under by 7.5 m, or 10.5 m over a tunnel, with
   the waves made smaller until the result is not too steep. The land never
   moves the road, so the road's height is settled before any land.

5. The road's dressing and structures follow: its bank, (circuit-banks);
   its kerbs, chevrons, traps and straights, (circuit-dress); the start;
   and its bridges and tunnels along the way, (circuit-structures), each
   clear of the crossings, the start, the traps and each other, on a
   stretch of the seed's length where the track is free, with no regard to
   the ground there.

6. The ground is the noise of `land.shader`, moved by the seed,
   (circuit-land), and lifted so its mean along the track is the track's,
   (chunk-lift), so the land neither buries the track nor leaves it high.
   The noise is never changed: no hill is put into it for a tunnel and no
   valley for a bridge. What the track wants of the land is expressed as
   bounds on it, the carve's, and the land is the noise held to them.

### The furniture, `chunk.inc`

All the furniture is worked out from the circuit alone, before any land:
a value for each sample, kept in the circuit, each table from those before
it.

1. The samples in a tunnel, and each tunnel's two portals,
   (chunk-tunnels).

2. The samples on a bridge, and those with no column under them at a
   crossing, (chunk-bridges).

3. Where a deck sits on a tunnel's roof, (chunk-seats).

4. A bridge's parapet and girder rising from its ends, (chunk-ramps).

5. The walls by the road under a crossing, their tops at the deck's
   underside, (chunk-underpasses).

6. The traps, cut back from the bridges, (chunk-traps).

7. The barriers, (chunk-barriers).

8. The stands, (chunk-stands).

9. Each portal's face, square to the road at the face as its block is,
   (chunk-faces).

10. Each portal's wing walls, (chunk-wings). These come last, because a
    wing's end is where the hill behind meets the cutting in front, and the
    cutting's edge is the road's edge with its gravel, barrier and stand,
    as the land has it. A wing's top is one straight line from the block's
    top down to that point.

The road is then built in pieces of 64 samples, (chunk-road). Each run of
furniture in a piece is a closed solid of its own: a section swept along
the track as a path, (path-make) of `lib/mesh/path.inc` and (sweep-along)
of `lib/mesh/sweep.inc`, its ends capped by their ears. A portal's band and
its wings are swept along paths of their own, (path-frames). A solid is
made of the piece's own samples only, so a run over a piece's end is two
solids, one from each piece, and no solid is made twice.

### The land, (chunk-land)

A chunk at level L is 32 cells each way, each cell 4 m times 2 to the L.
Each chunk is made in these steps:

```image
docs/diagrams/drive_land_section.cwb
```

```image
docs/diagrams/drive_tunnel_section.cwb
```

```image
docs/diagrams/drive_land_stages.cwb
```

1. The grid, (land-grid): the chunk with a place more all round, made
   +clay_reach, 32 m, bigger each way, each place at the ground's height.
   It is made bigger so that a road just past the chunk shapes it as it
   shapes the chunk next to it.

2. The carve, (chunk-carve). Each sample whose slab across the road reaches
   the grid, (land-slabs), gives each place in its slab a soft ceiling, a
   cutting's, and a soft floor, a bank's. Both are level with the road, as
   its level, grade and bank are beside the place, under the track and for
   a 6 m berm past its edge, the edge including its gravel, barrier and
   stand and drawn as a line from sample to sample. Past the berm the
   ceiling rises at 1.2 and the floor falls at 0.7. A place takes the
   lowest ceiling and the highest floor of every slab that reaches it.
   Where the road is special:

   * Under a bridge's span there is a ceiling only, kept under its girder
     with room beneath, and no floor, so the land is a valley under it. A
     deck sitting on a tunnel keeps no room.

   * Over a tunnel is its earth: a hard floor over its roof within the tube
     and a berm, 9 m over the road (its crown 7 m, its cover 1.5 m and
     0.5 m more), the roof's height kept so that a skirt stops there, the
     earth banked down each side at the bank's slope, 0.7, and no ceiling.
     So a tunnel goes through a hill where the noise is already that high,
     the natural hill left as it is; where the noise is lower, the fit
     raises the land to the floor, giving a bank of earth over the tube as
     long as the tunnel, its sides falling at the bank's slope to the
     noise, as a cut-and-cover tunnel is.

   * By a portal, the face's line divides the land: the tunnel's earth
     behind it and the cutting's land in front, with none of the cutting
     behind. Over the block is a hard ceiling at the earth over it. Behind
     a wing, the land is held to the wing's top for a cell plus the wall's
     thickness, and cut back from it at a cutting's slope, so no bank
     stands over the wall. Past the wings, the bank's end is cut back from
     the cutting in front as a slope, not a step.

   * Behind a wall by the road under a crossing, there is nothing of that
     road: the road over's bank is held by the wall.

3. The spread, (land-spread), in VP: every ceiling is carried on from its
   seed rising at 1.2 a metre and every floor falling at 0.7, each place
   taking the lowest ceiling and the highest floor of all, so nowhere is
   the land steeper than its slopes.

4. The fit, (land-fit), in VP: each height is held up to its floor and down
   to its ceiling, the ceiling winning; a cutting's top is eased onto the
   ground over a shoulder; and then each height is held
   between its hard bounds.

5. The grid is cut back to the chunk, (land-crop), and the same is made for
   the level up, a grid of twice the cell.

6. The normals, (land-normals), and the mesh, (land-mesh) of
   `lib/mesh/land.inc`: two triangles a cell, with the cells a portal's face
   crosses cut along it, as the next section describes, and a skirt hung
   1.5 cells from each edge. The cells not cut are then made of fewer
   triangles, (mesh-reduce) of `lib/mesh/reduce.inc`, each place kept
   within 5 cm of its height and of the level up's, with the chunk's border
   and every place where gravel or verge changes kept.

7. The trees, (chunk-trees), on the levels that have them: a spot every
   13 m of the world, a tree there by chance of the woods' thickness, none
   on what the road carved, on steep land or by a portal, each tree's foot
   on the triangle of the mesh under it.

So a bridge, a tunnel and a crossing in the same chunk need no rule of
their own. Each sample writes its own bounds, the lowest ceiling and the
highest floor win, the spread makes the slopes between, and two roads'
land meets with no step. Where two roads have no room for a slope between
them, the land is held to the lower: that place is a structure's to take,
a junction's, not the land's to decide.

### The cut along a portal's face

The land steps at a portal, from the cutting in front, low, to the
tunnel's earth behind, high. The mesh makes that step exactly, along one
line.

```image
docs/diagrams/drive_portal.cwb
```

* Each cell that the face's cut crosses, 5 cm behind the face and out to
  its wings' reach, is cut along it into a front and a back, each a fan of
  its own corners and the points where the cut crosses its sides.

* Each point's height is of the one grid on its side, along the cut,
  between that side's places next to it, so the land's edge along the cut
  is no staircase where the cut passes near a corner. Behind the cut, a
  point takes the top of what stands along the face there, the block or a
  wing, (land-edge), so the land meets the wall's top.

* The step between front and back is closed by a wall of the land, which
  the block and its wings hide, and left open across the mouth.

* Past the wings' ends nothing stands, the carve has the land run on from
  the cutting to the bank, and the cut makes no step there: its point lies
  on the cell's side as the grid has it. The same holds where the cut ends
  in a cell, and the next cell takes the point as a corner more.

* No point is made a hair from another. A step of less than a centimetre
  is welded into one point, and a place of the grid within a centimetre of
  the cut is on it, with its two points there. Each face is also moved a
  few centimetres along its way, (face-shift), so its cut keeps clear of
  the grid's places where it can: the least shift that leaves no place of
  the grid within 2 cm of its cut, else the one that clears the places of
  its mouth and leaves the rest clearest.

* The walls of the cut are lit by their own normals. The cut's points keep
  their own height as the level up's, because that level has the same step
  along the same face.

### Chunks that meet

Neighbouring chunks meet with no crack and no step, for four reasons:

* Every value is of the seed and the place, never of the chunk or its
  cell. The carve gives each place what the road wants there, and the grid
  is made 32 m bigger and cut back, so a slope from a road outside the
  chunk is in it as it is in the next. The heights either side of a border
  are the same to the millimetre.

* The reduce keeps every place on the chunk's border.

* A cut's point on a cell's side is worked out from that side and the
  cells either side of it alone, so both chunks make it the same, the
  grid's place more all round reaching past the border.

* Where a chunk meets a coarser one, its places between the coarse ones
  are not on the coarse edge. A skirt hangs from each edge, never into a
  tunnel's tube, so there is no crack to see through, and each vertex is
  brought to the coarse shape as it goes off, as Levels of detail
  describes.

### One child per job

The app keys each thing it asks for: a land chunk by its level and place, a
piece of the road by its number, and a tree's mesh by its kind and level.
It asks for a key only while it knows nothing of it. The farm, `Jobs` of
`lib/task/jobs.inc`, gives each job to one child. A child that dies, or
says nothing past its patience, is started again and its job given out
again, and an answer from the child it replaced is ignored, (:answered), so
one answer is taken for each key and nothing is drawn twice.

The meshes are kept, and those the view no longer wants, the furthest
first, are let go of once the budget, 160 MB of meshes, is passed. A chunk
let go of is asked for again if it is wanted again, and made the same. A
new circuit sends the answers to a new mailbox, `(. jobs :reply_to)`, and
starts the children again, `(. jobs :restart)`. A child goes once it has had nothing to do for
30 seconds, +child_waits, so a ride held still does not keep a node's
worth of children and what they made, and the farm starts another
when it is needed. The circuit itself is made first by a child, and every
child makes its own copy of it from the seed as a job first asks for it,
keeping the last eight.

### Levels of detail

* There are seven levels, from 128 m to 8 km a chunk, with the four chunks
  of the top level round the middle. A chunk is drawn as its four finer
  ones when its nearest edge is within 1.7 times its size of the eye, a
  figure the ladder of detail changes, so every place of its four is at
  least as far away.

* A square is drawn by its four finer chunks if all of them have come,
  else by itself, else by the finer ones made already, (land-made). A chunk
  split but not yet whole is asked for too, from level 1 up, to cover the
  gap. There is never a hole.

* Each vertex also carries the next coarser level's height and normal at
  its place: on one of that level's places its own, and between two of
  them along a row, a column or the diagonal its cells are cut on, their
  mean, as its triangles have it. `land_vertex.shader` brings the vertex to
  them from 0.6 to 0.95 of the way to where the coarser chunk is split,
  (land-morphs), with `land_morph.shader`'s (morph-blend), (morph-place)
  and (morph-facing). So by the time the coarser chunk takes its four's
  place, they are its shape, and nothing pops.

* Past the levels with trees, the land is eased flat to the track's mean
  height, (land-flat), and the sky has the rest.

* The sun's shadow map draws the land brought to the next coarser level as
  the view does, as seen from the eye it was drawn from, so a shadow does
  not jump as a chunk changes level.

* Trees are on levels 0 to 2. Each kind's mesh at each level is made once,
  (Mesh-iso), and every tree of a kind in a chunk is an instance of it.

```image
docs/diagrams/drive_lod.cwb
```

### The vector graphics

The map in the top right is drawn with the vector library,
`gui/path/lisp.inc`, `docs/reference/vp_classes/path.md`, and filled on a
canvas, (:fpoly), `docs/ai_digest/rasterization.md`. The road and its edges
are stroked with round joins, (path-stroke-polyline); the kerbs and dashes
with butt caps; the cars' dots are arcs, (path-gen-arc); and the panel is
a rounded rectangle, (path-gen-rect). The 3D kit's paths, `lib/mesh/path.inc`,
are frames along the track for what is swept, and are not the vector
library's.

### How its meshes are checked

* The measures are those of `lib/mesh/check.inc`, `docs/lisp/mesh.md`:
  spikes and horns steeper than the land's slopes, (mesh-steep); knife
  edged crests, (mesh-folds); vertices a hair apart, and slivers,
  (mesh-hairs); points over or under their grid, (mesh-overshoot); holes,
  (mesh-open-inside); doubled edges, (mesh-edges); and triangles turned
  against their normals, (mesh-misturned).

* The land scanner makes every land chunk along a circuit at levels 0 and
  2 and measures each one, writing a line for each fault: its kind, the
  circuit, the level, the chunk, the place and the value, the place
  classed by where it is, by a portal, by a crossing, by the road or out
  on the slope. With them it checks for land in a tunnel's bore by its
  face, and compares the heights either side of each chunk border to the
  millimetre.

* The scanner is run over thousands of circuits at once, in parallel
  sessions, overnight; a fault is looked into as it shows, and a fix is
  kept by its counts, `docs/ai_digest/land_and_structure.md`.

* A place is seen as the app draws it. Drive saves what its last frame saw
  to `drive.tre`, :eye :look :up :right :spread :size :at :sample :land, so
  a view can be rebuilt; a circuit and a ride set there are opened on a
  hidden desktop and the window grabbed, leaving the user's screen
  untouched.

## How a frame is drawn, in order

What is built is drawn by `app_impl.lisp` a frame at a time, on the GPU or by
the nodes, `lib/gpu/render_farm.inc`, `docs/ai_digest/render_farm.md`.
Each step uses what the one before it found.

```image
docs/diagrams/drive_frame.cwb
```

### What is wanted, and asked for

1. The ride goes on: the user's car, the other cars, and the eye, 6.5 m
   behind and 2.1 m above the user's car, looking 20 m ahead of it; and the
   day's light, `(Day)` of `lib/gpu/day.inc`, eight times slower than
   Flight's.

2. The land's tree, (land-cover), is walked down from its four roots at the
   top level, every chunk whose nearest edge is within split_at times its
   size of the eye split into its four, (land-split?). It is then walked
   up, finest first, finding what draws each square: its four if all have
   come, else itself, else what of it has, (land-made). A chunk not known
   is asked for. Levels of detail, above, says why this leaves no hole.

3. The farm's order is set each frame as the eye moves on, (job-far): the
   circuit first, then each kind of tree's meshes, then every piece of the
   road, few and wanted all the way round, asked for once as the circuit
   comes; then the land, all of it ahead of the eye, nearest first, before
   any behind it.

4. The meshes kept are held under +cache_most, 160 MB, (chunks-trim): the
   land furthest from the eye that the view does not want is let go of,
   never a chunk it draws, or that chunk would be asked for again at once.

### What is drawn of each thing, and how fine

* The land: each chunk the tree draws whose box is in the view,
  (view-box?) of `lib/math/view.inc`, tested against the sides of the
  view, (view-sides). Its level of detail is its level, as Levels of
  detail, above, describes.

* The trees: six kinds, conifer, broadleaf, poplar, bush, pine and birch,
  each a field made into a mesh by (Mesh-iso) at three levels, sampled 15, 7
  and 3 across, most of them, 240 to 860 triangles, 32 to 180 and 12 to 44,
  +tree_sizes, and made once a circuit by the farm. A chunk of
  level 0 to trees_to, 2 at the top rung, draws its trees, each kind's
  mesh at the chunk's level drawn as every tree of that kind in it, an
  instance, (definstance) in `tree_vertex.shader`, giving where its foot
  is, its size, turn, tint and lean. So the trees reach as far as level
  trees_to is drawn, some 1.7 km, and come in with their chunk. Each vertex
  of a crown carries its place and normal on the crown a level coarser,
  and the vertex shader brings each tree to that shape by its own
  distance, over the same stretch the land is brought to the next coarser
  level, so a chunk's trees are the shape of the coarser chunk's as they
  change places.

* The road: no levels of detail. A piece of 64 samples, +road_piece, is one
  mesh, drawn whole when its box is in the view; there are few pieces, and
  the road near the eye is what is looked at.

* The cars: each mesh, a body and a front and a rear wheel, at three
  levels, `car.inc`, +car_levels. A car is drawn within +cars_reach,
  1.5 km, and no more than 3.5 m outside a side of the view, +car_seen: its
  finest within +car_fine, 40 m, its next within +car_coarse, 160 m, and
  its coarsest past that; the user's car always at its finest: 10,720
  triangles, its wheels with it, 4,854 and 2,024. What is small is not on
  the coarsest, `car.inc`'s tables that end in near. Every car's
  piece of a mesh is an instance of it, all of one mesh in one draw.

* The sky and the moon are drawn last.

### The passes

When the GPU draws the frames, a frame is a series of passes, each a
picture, in this order:

```image
docs/diagrams/drive_shadow_maps.cwb
```

1. The sun's shadow map, only in a frame that draws it again,
   (sun-update). It is drawn again once its middle, 293 m ahead of the eye,
   +sun_ahead of +sun_size, has moved +sun_moved, 90 m; the view has
   turned, its way's cosine under +sun_looked, 0.866, some 30 degrees; the
   sun has turned, its way's cosine under +sun_turned, 0.99996; or
   +sun_every, 3 s, has gone; and never with the sun lower than +sun_low.
   Its back is a few metres behind the eye, so no pixel of it is spent on
   what is out of view, and turning the view draws it again before what the
   view turns to is off it. It is 4096 pixels across 610 m, some 15 cm a
   pixel, and 1500 m deep, (sun-lens) of `lib/gpu/sun.inc`, its middle
   moved a pixel at a time so a still world's shade does not crawl. It
   holds the land within 610 m of its middle, each chunk's trees, and the
   road there. The land is drawn brought to the next coarser level as the
   eye then saw it, `land_morph.shader`, and the eye is kept with the map,
   sun_eyes, the last four, so the view looks its shade up where that land
   was drawn and a chunk changing level does not move its shade. It is a
   pass of the frame, kept on the GPU, with nothing read back.

2. The cars' shadow map, `near.shader`, each frame the sun's is on: the
   cars alone, 2048 pixels across 40 m, 2 cm a pixel, 120 m deep, its
   middle 18 m ahead of the eye and its back 2 m behind it, lit from the
   direction the sun's shadow map was drawn from, not the sun's direction
   now, so a still car's shade is still. Then the fine map, the cars again,
   2048 pixels across 8 m, 4 mm a pixel, 40 m deep, round the car the
   view follows, whatever car is nearer the eye, centred on it exactly,
   `(sun-lens)` with no texels to step by: given the nearest car, one
   close behind out of the picture took it, and the car seen had the
   cars' coarser map.

3. The sub-frames, as many as the rung says, each the whole scene, sent
   once, `lib/gpu/sub_frames.inc`.

4. Their mean, drawn over the frame, `lib/gpu/shaders/frames_mean.shader`.

Within a sub-frame the scene is drawn in this order: the land, each
level's chunks together so a level's inputs are packed once; then the
trees, so the land in front hides those behind it first; then the cars;
then the road; then the moon and the sky, behind all of it. The picture is
cleared to the haze's colour.

When the nodes draw the frames there are no sub-frames and no cars' shadow
map. The frame is drawn in strips by the nodes of the machine, and the
sun's shadow map by a render of its own, two pictures, one drawn while the
other is read, (Sun-map) of `lib/gpu/sun.inc`.

A frame is begun only when the last is whole, and no sooner than its own
work times +pace, 4, after the last began, or 2 when the GPU draws, so the
app's task leaves the rest of its node to the others.

### Smoothing, the sub-frames

A frame is the mean of up to four sub-frames, +sub_frames_most. Each is the
whole scene moved by the GPU a part of a pixel, (gpu-frame-jitter), round
a ring 0.35 of a pixel from the pixel's middle, +sub_frames_reach, the ring
tilted by +sub_frames_tilt. On each odd frame the ring is turned half the
way between two of its places, (sub-frames-turns), so in two frames a pixel
is caught at twice as many places, four, six or eight, and the eye sees
their mean.

Because every sub-frame is all of the scene, whatever changes within a
pixel is smoothed: edges, the road's grain, the sheen's glints, the grass's
dapple and the edges of shade. The sun's and the cars' shadow maps are read
moved the same as the sub-frame, (jitter), so the edges of shade are
smoothed too. The morph is the same in every sub-frame, being of the eye,
not of the pixel, so it adds nothing to smooth. The line of status says
AA 4, 3, 2 or off.

### The ladder of detail

How much is drawn fits the machine, (Details) of `lib/gpu/detail.inc`.
There are two ladders: the CPU's, for what building a frame takes, and the
GPU's, for what a pixel takes. Only the one holding the frames back moves,
keeping them between 55 and 60 a second, +detail_under and +detail_over.
It starts at the least detail and steps up while the frames are fast, and
the rungs it ended on are kept in `drive.tre`. A new circuit holds it for a
few seconds, (:hold), while its world is made.

The CPU's ladder, +cpu_rungs, sets trees_to and split_at:

| rung | trees on levels | split at |
|------|-----------------|----------|
| 0    | 0 to 2          | 1.7      |
| 1    | 0 to 2          | 1.4      |
| 2    | 0 to 1          | 1.4      |
| 3    | 0 to 1          | 1.15     |
| 4    | 0               | 1.15     |

The GPU's ladder, +gpu_rungs, sets the grain's reach, the sheen, the
dapple's reach, the sun's shade and the sub-frames:

| rung | grain | sheen | dapple | shade | sub-frames |
|------|-------|-------|--------|-------|------------|
| 0    | 1     | 1     | 1      | on    | 4          |
| 1    | 1     | 1     | 1      | on    | 3          |
| 2    | 1     | 1     | 1      | on    | 2          |
| 3    | 0.5   | 1     | 0.5    | on    | 2          |
| 4    | 0.5   | 0     | 0.5    | on    | 2          |
| 5    | 0.5   | 0     | 0.5    | on    | 1          |
| 6    | 0     | 0     | 0      | on    | 1          |
| 7    | 0     | 0     | 0      | off   | 1          |

(detail-set) sets them. A smaller split_at splits chunks nearer the eye, so
fewer are drawn, and the land and the trees are brought to the next coarser
level nearer too, (land-morphs) being of it; fewer levels with trees draw
fewer trees, and nearer.

## The driver, trained

A car's driver, a network, sets the car's two settings, as the user's hand
does: its steering wheel, x, -1 to 1, full lock left to full lock right;
and its one foot, y, -1 all the way on the brake, 0 off both, 1 all the way
on the throttle. `race.inc` drives the car by them, (race-steer): its wheel
turns it as sharply as it is turned, less lock the faster it goes,
(race-lock), only as it rolls, its tyres holding at any speed but scrubbing
its speed past 3 g across, so too fast for a bend it loses more than
braking for it would have; its foot moves toward y no faster than 4 a
second, so none stamps from the brake to the throttle in no time, its speed
of its foot, (car-speed), its gears changed for it by the semi-automatic
box, (gear-next). Nothing steers it, nothing brakes it, for a bend or for
another car: what it does has its consequence, as the user's does. The
kerb is free, the grey past it treacle, a barrier 0.8 m into it.

Cars are solid. One that runs into another's back is held at it and
bounced off it, as much slower than it as it was closing on it, so pushing
on another costs speed every time. Beside another a car closes no faster
than the gap left allows and never steers further into it; in past a give
of 0.2 m it is pushed off by how far it is in, no faster than 1.2 m/s, so
the two drive apart. A touch is counted as it begins, as many touches as
the car's blame, (touch-blame): the unit vector to the other car, along
and across the road, dotted with its own way, 1 dead ahead, 0 beside, below
0 behind, 1 touch and 2 more as far as the other is ahead of it, so running
into another's back is 3 and being run into 1. Cars moved one after another
in a step see each other as at one time, (car-s-then). The grid's slots
are F1's 8 m apart, its columns in the middle of each half of the road.

### The network

A network drives a car by what that car sees, (car-sight), 38 numbers,
each -1 to 1: its speed, where it is across the road, where its wheel is,
how far it heads across the road's way, and where its foot has got to; at
10, 20, 40, 80, 160, 320 and 480 m ahead, how sharply the road bends at
its sharpest since the place before, of the circuit's samples,
(race-sharpest), so a hairpin between two places looked at is seen as
sharp as it is, how far the road has turned by there, and how hard it would
have to brake to be at the speed it takes that sharpest bend by there,
(race-top), of its brakes, as a driver judges a bend coming; the road
alone, as a driver who has learnt the circuit knows it, no line given it,
its line its own to find. And the two cars nearest ahead and the two
behind within 100 m, how far, how far across from it and how much faster.
It sees what it set only as the car has done it, as a driver feels it.
Its three outputs are its wheel and its foot, each the middle of a bell
it draws from as it learns, the middle itself as it races, (race-nn),
asked each tenth of a second and held between, as it learns, and its
value, what it expects to earn from where it is, which only its learning
uses, `lib/nn/rl.inc`. One of an older kind, that does not see as this,
asks nothing and sits still.

### How it is learnt

Each network's weights are learnt by reinforcement, PPO, `lib/nn/rl.inc`,
from real races on the demo's circuits; only the shape of the networks is
evolved, `train.lisp`, run headless on the mesh, for as long as it is
left to:

```code
lisp -r (import {apps/demos/drive/train.lisp}) (train-run)
```

* A driver learns by racing, `train.inc`, (trial-learn): a race of ten
  laps from the grid behind the start line against seven of the others,
  picked by the race's seed, its seat picked by the seed too, front,
  middle or back, so it learns to race, to follow and to pass. Every tenth
  of a second it draws its wheel and foot from its bells, nine tenths of
  each try kept from the last, so a try lasts a second or so and a brake
  tried is a brake, and is told what that earned: a point each 100 m it
  went, half a point for each place it gained, a little for each act, so
  standing still costs, a twentieth of a point an act on the kerb and a
  point an act in the grey past it; at the end of each lap, its order
  across the line, first half a point times the lap's number, last none,
  so a place held counts all race and the later laps most; and at the
  finish its place, first a point, last none. Touching costs it nothing
  as it learns: a cost there made drivers that hung back behind others and
  never passed; it is charged as they are measured, below, and the bounce
  makes it slow. A race too slow is called off at 15 m/s, and a car stood
  still, under 1 m/s for 10 s, is out: the learner's race ends there, all
  it might have earned after lost, and another car is parked off the road
  where it stopped. After each race it learns from all it was told, PPO's
  few passes, looking 250 acts ahead, 25 s, a horizon of 0.996, at a rate
  of 0.001 that halves by its 300th lap, so it settles on what it has
  learnt.

* A step is a job of a farm for each driver, a race, `train_child.lisp`,
  a child a node of the mesh but those that show a desktop, so the step's
  races run at once and the apps of the one at the machine keep their
  pace; the drivers' races of a step are on the same circuits. The farm
  is as quick as its slowest job, so a mesh of at least as many nodes as
  there are drivers runs a step in one wave.

* A driver is its shape, (depth widths act), its hidden layers each of
  its own width, 2 to 5 of them of 8 to 64 units, relu, never past that
  floor and ceiling, its network and its bells' spreads; and a car's
  colour, black or a livery, the colour it is shown in everywhere. How it
  learns is the same for all, PPO's usual numbers.

* The drivers are a population, 15 of them unless told, a race seating
  eight, each generation a round: each learns four steps, then each is
  measured alone on sixteen circuits none learnt on, time trials, a job a
  driver a circuit, by how many seconds sooner it is home than the
  circuit's mean; and in traffic, two races of ten laps on each of the
  first four, grids of eight turned on each time so each meets the others,
  by how much sooner it is home than its race's mean, half a second more a
  touch, as many as its blame: alone only, a driver was never measured
  racing, and the drivers it made hung back. A driver's fitness is that less what
  its size costs it, 50 ms a race each thousand weights, the pressure of
  parsimony, so a bigger network earns its size. The fittest four go on
  as they are; every other place is a copy of one picked by roulette,
  each as likely as its fitness makes it, its network and all it learnt,
  and half the time its shape changed a step, a layer added or taken out,
  widened or narrowed by 8 units, `lib/nn/shape.inc`. What it learnt is
  kept as far as the shape lets: a layer added passes on what it is given
  and a layer widened shares out its copies, as Net2Net has them, so the
  network is as it was. Each copy takes the colour of the one whose place
  it takes. So only the shape is evolved, and the weights are learnt, in
  real races.

* The training keeps its own state, `training.tre`, git leaving it out,
  as a run starts, before each measure and after every round: every
  driver's shape, network, spreads, steps learnt, gain and colour, best
  first; its history, each driver's steps, the measures, the drivers
  joined and dropped, the tests and what was published, the last 16 steps
  of it; and the drivers last published. A run starts from it, else from
  what it last published, `trained.tre`, else the user's roster,
  `drivers.tre`, else from new drivers, so it is stopped and started at
  will, and its history goes on across runs.

* `trained.tre` and `race.lz4` are only ever published to, and only with
  better drivers: after each round the new best eight and those last
  published are each timed alone on four circuits named of fixed seeds,
  the same each round; the new are published only if their mean time a
  lap is less, with a race of them, the eight together on the round's
  first circuit, recorded, the race the app's live mode plays. The training never writes
  `drivers.tre`, the roster the app drives with: what it publishes is
  offered to the user, and to every other user on the mesh, in the
  Telemetry app's Drivers tab, docs/apps/telemetry.md, and the user picks
  which drivers the roster keeps and which eight race. Committing the
  roster is the user's, when it is worth it.

### Watched as it learns

Everything the training does is said as it goes, `lib/task/watch.inc`,
to the Telemetry app on any machine of the mesh: each driver's step and
each race as it lands, the measures, the drivers given up and copied, the
best network. The measure's races are recorded as they run, everything
a race says, each circuit named by two words of the dictionary,
`lib/text/english.txt`, every car's place, lap, gap, laps and what its
driver asks of it four times a second, with the circuit's plan,
`plan.inc`, lz4 compressed to memory, `lib/streams/stages.inc`'s
(stages-write), and sent back with each race's answer. After each round
the best driver's race it won, or its first, is kept, `race.lz4`, the race
the app's live mode plays, beside `drivers.tre`; the rest are let go of.
The two are published together, committed by hand when a training has
made drivers worth keeping, not every round. A Drive in live mode says the race as it plays it, so
the Telemetry app sees the training's race in that Drive's tab.
