# Drive

`Drive`, in the demos, is a ride round race circuits in a land made as it is
seen. Any name makes a circuit, the same one every time and on every
machine, and the land round it, its woods and the horizon are chunks made by
a farm of children as they come into view. It plays the user's Jukebox
favourites behind it.

This is its first stage: the circuits, the land, the woods, the day and the
night. The eye rides round over the middle of the road, at the speed and
in the gear a car would be, heard but not yet seen. A car, its springs
and an autopilot that takes the bends come next.

## What is in it

* The circuits: a closed road, one smooth line, a loop, a figure of eight,
  a knot that crosses itself two or three times in a line across its
  middle, or a ring, twice round a middle, crossing itself three or five
  times round it, over and under; flat or hilly, flowing or tight, all of
  it of the name's seed. Its height rides the land, smoothed
  to its grade, and it leans into its bends, a few of them the other way.
  A pick of the seed that turns back on itself, a kink, is never taken.
* The road: white lines along its edges, red and white kerbs where it bends,
  a chequered start line, behind it the grid, a chequered bar ahead of
  each car's slot, gravel traps outside its sharp bends, deepest where a
  car that runs wide would go.
* The other cars: seven of them in front on the grid, this one last, a
  side of the road a row. Each drives the line, quick as it is, a little
  under the plan, kept off the one in front by a gap of its own and a
  time's worth of its speed, the gap breathing in and out at its own
  pace, so the field bunches and strings out; never nearer than a floor,
  and closing no faster than it could brake from. None overtakes. This
  one keeps close behind the last, as near as it can be without touching,
  a little over its plan to catch up. Each points along its own path
  across the road, so it does not slide round a bend, banked with the
  road, on it. The road, the line and the plan are read off a curve
  through their samples, Catmull-Rom, so nothing turns in a step at each,
  and a car goes round as far as its speed takes it along the path it is
  drawn on, measured on that path, so it does not surge to and fro. A driverless F1 car,
  car.inc: a lofted body and sidepods, a floor, wings and their
  endplates, the wishbones; its paint a metallic under a clear coat, the
  sky and the sun's glint in it and flakes near the eye, its second
  colour so, the carbon dark, the tyres a matt black rubber and the
  wheels' ten spokes polished alloy. The body and each wheel are a mesh
  at three levels of detail, each car an instance of them, (definstance);
  the wheels turn as far as the car rolls, the front ones steer with the
  line's bend, shown three times the true angle, too small to see.
* Bridges where the road crosses itself or stands high over the land for
  60 m or more: a concrete girder on columns, red and white parapets that
  slope down into the bank at each end. Lower or shorter, the road is on a
  bank of earth. A road over another in a tunnel is on the ground.
* Tunnels where the land stands well over the road: a concrete portal in its
  cutting, its top following the land across it, the cutting's floor before
  it and the hill whole over it, a red and white band round the arch, a
  walkway each side, lit warm by lamps along the roof.
* The land: rolling hills cut and banked to the road, ridges in the hilly
  ones, hills rising far off to the horizon. The grass is colour alone: a
  green wandering to a meadow's over tens of metres, patches a few metres
  across a little yellower or bluer, lighter or darker, their edges
  wandering, and soft clumps near the eye, each gone while it is still a
  pixel or two across, as seen low it would streak. Rock where it is
  steep, its edge ragged, grey to warm, in bands up its face and blocks
  near the eye that turn it. The gravel traps light and dry to grey and
  packed, in mounds, rippled near, stones and grit filtered along the way
  they are seen, earth at their edge.
* The tarmac: a grain of stones near the eye, gone as a pixel grows as
  wide as a stone, of how far off and how slant it is seen, so none
  shimmers, and a sheen towards the sun.
* The woods: conifers, broadleaves, poplars and bushes, thick where the
  woods are and few in the open, kept off the road. Each kind its own
  green, each tree a little off it, a bush more; each its own height and
  width, its own turn, and a lean, more downhill on a slope. Every tree of
  a kind and level of a chunk is an instance of the one mesh, drawn
  together, (definstance). Past the nearer woods the land is the colour
  of the woods where they are thick.
* Shade from the sun: one map of the world near the eye, 720 m across,
  drawn from the sun all one way, how far what is nearest it is, of the
  land, the road and the trees, lib/gpu/sun.inc. Each face is lit by as
  much of the sun as reaches it there: a tree's shade, a bridge's, a
  hill's, a crown's own. When the GPU draws the frames the map is a pass
  of the frame, drawn and kept on the GPU, nothing read back; when the
  nodes do, it is drawn by them. Drawn again as the eye goes 90 m, or the
  sun turns. A face looks the map up where it was drawn, not brought to
  the level up, and a little out from itself, so it is not in its own
  shade. The cars are in a map of their own, near.shader, 48 m across
  ahead of the eye, 5 cm a pixel, drawn each frame as they move, when the
  GPU draws the frames: each shades the road, the others and itself, as
  sharp as it is, and the hills and the trees shade it by the first.
* How much is drawn fits the machine: a ladder of rungs, (Detail) of
  lib/gpu/detail.inc, steps down as the frames go slow and up as they go
  fast: the grain and sheen of the road, the clumps of the grass, the
  sun's map, how far the trees are drawn and how soon a chunk splits.
* The trees morph between their three levels of detail, as the land
  does, each crown brought to the coarser one's shape before they change
  places, each by its own distance, out to some 1.7 km.
* The car's line: the one the road holds that bends the most evenly, as
  K1999 finds it, out wide into a bend, in at its tightest and out wide
  again, a hairpin as wide as the road goes, the middle where nothing
  bends; from a start in the middle of the road, taken up over its first
  300 m. The view looks the way the car goes along it.
* The car's sound: it goes by a speed plan, as fast as its line takes each
  bend and
  all its braking before it turns in, through eight gears as an F1 car's, a
  long first and the rest close, changing up with the clutch out a moment,
  the revs rising to a higher top in each higher gear; it changes down for
  a bend as it brakes, one gear at a time, to the gear of the bend, holds it
  round the bend, and pulls through and out, changing up as the road
  straightens. The engine is the recording of a race
  car played at the pitch of its revs, what is too high to play at that
  pitch filtered out, louder and echoing in a tunnel. Crowds at the start
  line, the longest cheer, on each bridge over the road and at each tunnel's
  mouth, each cheering as the car comes near, fading and moving from side
  to side as it goes by, muffled while it is in a tunnel.
* The day: the sun, dusk, a night of stars and a full moon opposite the sun,
  and dawn, eight times slower than Flight's, so a lap is in much the same
  light. By night two headlight beams light the road ahead.

## Using it

* The toolbar: the circuit's name, any name, Enter to make it, "boring" the
  first time; the ride held still or let go on; the song before, play or
  pause and the song after, of the user's Jukebox favourites. The play button's tip is the song's name.
  Entering the name of the circuit it is on again goes back to the grid.
* The map in the top right: the plan of the circuit, the start in red, the
  eye a black dot with the way it looks, and each other car a dot of its
  paint; a third of the picture's height.
* The slider under it: the time of day.
* The window's max and min buttons: 1024 by 768 and 640 by 480.

The circuit by its name, where round it the car is and whether
it is held there, the size, the music and the time of day are kept in the
user's `drive.tre`: so a place held is there again to look at.

## How it is made

`apps/demos/drive/`:

* `circuit.inc`: a circuit of a seed, `(circuit-make seed)`, and the seed of
  a name, `(circuit-seed name)`: the plan, the height, the bank, the kerbs,
  chevron places, gravel traps and straights.
* `resample.shader`: the engine's loop read at a step, a kernel run on
  the CPU, so its pitch is the revs', each sample the mean of four across
  the step.
* `line.shader`: a pass of the car's line round the circuit, each place
  moved across the road till the line bends there as the mean of the bends
  either side, K1999 of Remi Coulom, a kernel run on the CPU.
* `chunk.inc` and `child.lisp`: a chunk of land at a level of detail, carved
  to the road, and its trees, or a piece of the road with its bridges, and
  the child of a `Jobs` farm that makes one.
* `trees.inc`: the kinds of tree, fields made meshes by `(Mesh-iso)`, each
  kind's at each level once; a chunk gives the places of its trees, each an
  instance.
* `land.shader`: the land's height and its woods, shared by the shaders and
  called from Lisp, `(shader-vp-func)`.
* `look.shader`: how a face is lit, by the day and by the headlights, and
  the haze, for the shaders of the land, the road and the trees.
* The shaders, a pair for each kind of thing drawn: `land_`, `road_`,
  `tree_` and `car_`, each a `_vertex` and a `_lit`, and a `_sun` vertex
  shader of each for the sun's map, the cars' for theirs, with
  `lib/gpu/shaders/sun_depth.shader`.
* `near.shader`: the cars' sun map read, as `lib/gpu/shaders/sun.shader`
  reads the sun's, sharing its `(sun-blend)` and `(sun-slant)`.
* `car.inc`: the car's meshes, its body and its wheels, made of tables of
  its shape.

The land is a tree of chunks, each 32 cells across, 128 m at the finest,
each level up twice as big and as coarse, to the horizon. A chunk whose
nearest edge is near enough the eye is drawn as its four finer ones once
all of them have come, else as itself, else by the finer ones made already:
there is never a hole. Each place of a chunk has too the height and normal
the chunk a level up has there, and the land's vertex shader brings it to
them over the last stretch before the two change places, so a chunk is
already the shape of the one that takes its place and nothing pops.
Each chunk is of the circuit's seed and its place alone, so any child makes
it the same. The farm makes what the view wants, those ahead first and the
nearest first, `docs/ai_digest/render_farm.md`, and the meshes are kept,
the furthest that the view no longer wants let go of past a budget. A new
circuit is new answers from the same children, `(. jobs :reply_to)`, who keep
what they have made that is not of a circuit. Only the chunks and the road
whose bounds are in view are drawn, `lib/math/view.inc`.

The day, the sky and the moon are the library's, as Flight's are:
`lib/gpu/day.inc`, `lib/gpu/shaders/day_sky.shader`, and the moon's
`lib/gpu/shaders/moon_vertex.shader`, `moon_lit.shader` and its map,
`lib/gpu/data/moon.cpm`.
