# Drive

`Drive`, in the demos, is a ride round race circuits in a land made as it is
seen. Any name makes a circuit, the same one every time and on every
machine, and the land round it, its woods and the horizon are chunks made by
a farm of children as they come into view. It plays the user's Jukebox
favourites behind it.

The circuits, the land, the woods, the day and the night, a field of cars
on each circuit, and this car, driven by an autopilot, by the autopilot
with a hand on it, or by hand. The eye rides behind this car and over it.
Its springs come next.

## What is in it

* The circuits: a closed road, one smooth line, a loop, a figure of eight,
  a knot that crosses itself two or three times in a line across its
  middle, or a ring, twice round a middle, crossing itself three or five
  times round it, over and under; flat or hilly, flowing or tight, all of
  it of the name's seed. The track is made first, the land fitted to it
  after: its height is its own, waves of the seed, the longest the
  highest by the square of how long, so the long climbs carry it, four
  times its hills, kept to its grade and no crest or dip sharper than
  600 m round. Where it crosses itself the two roads are moved together
  or apart till each crossing is just clear, 7.5 m, 10.5 m over a tunnel,
  all of them found the once, and a circuit whose bumps would then be too
  steep or sharp has its waves made a fifth less till they are not. Its
  climbs reach some 20 to 60 m, the land fitted to them. It leans into its bends, a few of
  them the other way. A pick of the seed that turns back on itself, a
  kink, is never taken. No bend is tighter than 15 m round: where the
  spline puts all of a hairpin's turn at its control point, a corner of
  a few metres, the stretch round it is eased till its turn is spread
  along it, so the hairpin stays a hairpin and the cars drive round it,
  not pivot.
* The road: white lines along its edges, red and white kerbs where it
  bends, standing a little proud, rising at each end; a chequered start
  line, behind it the grid, a chequered bar ahead of each car's slot;
  gravel traps outside its sharp bends, easing in and out, deepest where a
  car that runs wide would go, each ending short of any bridge, never on
  a deck. The track is always a solid: the road, a
  flat concrete edge 3 m out each side, its sides and its underside.
* Barriers of red and white concrete behind each gravel trap, outside the
  kerbed bends and along both sides of the start, joined where two come
  close, every run sloping down to the track at each end, never a square
  end; on a bridge they run on into its parapets as one wall. A trap's
  barrier stands straight at the trap's full width, from before it rises
  to after it is down, the gravel tapering in inside it, the land level
  out to it and its stand behind it.
* Stands either side of the start, of the road under each crossing, of
  each bridge and outside each tunnel mouth: five steps rising away from
  the road, the crowd on them, solid end walls sloping from front to back,
  each stand only where the road's edge is built, off any bridge and out of
  any tunnel, the land level a berm past its ends,
  aisles of black rubber treads up the middle and at both ends, a thin
  white strip over each aisle step's edge against wear.
* The other cars: seven of them in front on the grid, this one last, a
  side of the road a row. Each drives the line, quick as it is, a little
  under the plan, kept off the one in front by a gap of its own and a
  time's worth of its speed, the gap breathing in and out at its own
  pace, so the field bunches and strings out; never nearer than a floor,
  and closing no faster than it could brake from. None overtakes another.
  They race this car: one it is in front of, in its way, follows it as it
  follows any car, and one it draws alongside moves over off its line to
  leave it a car's width, on the side it is, kept on the road, and back
  once it is clear, so a car dived up the inside gives it the bend. Each
  points along its own path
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
* This car, black, a red light at its back, driven three ways:
  * By the autopilot, as the others are, as close behind the car in its
    lane as it can be without touching, a little over its plan to catch
    up.
  * Point: the autopilot with a hand on it, which plans a path and
    drives it exactly, never sliding, never at the road's edge. Each
    frame its path is a curve from where the car is, the way it points,
    to where it is committed to be half a second ahead, the path it
    planned before; and from there a curve to its line, two seconds
    ahead, pulled towards the side of the road the pointer is, all the
    way to that edge; and on along that line. The faster it goes the
    more of the path ahead is committed, so the hand places it closely
    at a hairpin and only shapes the line far ahead at full speed. Its
    speed is the pace the hand asks, never faster than it can take each
    bend of its path and slow in time, a few hundred metres ahead, so a
    poor line costs time and never runs it off. It comes up close behind
    a car in its lane, and may go a little faster than the field, to
    pass.
  * Drive: by hand, all of it, its handling `handling.inc`'s: a car seen
    from above as a wheel at each axle, its tyres gripping more as they
    slip to a peak and less past it, its weight going back as it pulls
    away and forward as it brakes, what an axle gives to pulling or
    braking taken from its grip across. So it runs wide turned in too
    fast, steps its back out given too much throttle out of a slow bend,
    and tightens its line if lifted in one. An aid keeps it from spinning:
    it turns no faster than its grip holds at its speed, and slides no
    more than 20 degrees across the way it points. The road's edge is a
    wall: at it the car goes no further out, loses speed scraping along
    it and turns to run with the road. It is held a car's width off one
    alongside and never nearer the back of one in its lane than the
    autopilot would come.

  Every car pulls away as hard as its tyres let, then as its power, and
  the air's drag holds it at its top speed, 342 km/h, lifting off at it
  about 1 g.
* Crossings: a bridge over the road under, its girder on columns set
  wider the more acute the crossing, walls by the road under meeting the
  deck's underside exactly and ending square under its sides, a corner
  on the side's line and the deck overhanging the rest, never the wall
  out past it; or, where the seed
  picks it and the crossing is near square, the road under in a short
  tunnel and the road over on a deck sitting on its tube.
* Bridges and tunnels along the way as well, up to two of each, placed by
  the seed clear of the crossings, the start, the traps and each other.
  A bridge is a concrete girder on columns, its parapets on the barriers'
  line. A tunnel is a tube, an upturned U level across, the road its floor,
  a red and white band round its arch, a walkway each side, lit warm by
  lamps along its roof; at each end a solid block of concrete round the
  bore, the land cut along the block's face. Each side of the block a
  wing wall in the face's plane, (chunk-wings): its top one straight
  line from the block's top down to where the hill behind meets the
  cutting in front, the road's edge its gravel and stand too as the land
  has it; the cut along the face across the block and both wings takes
  the wing's top as its height behind, the land just behind held to it
  and cut back from it at a cutting's slope, so no bank stands over the
  wall; past the wings the bank's end cut back from the cutting in front,
  a slope, no step. Each face square to the road at the face, as the
  block is, and moved a few centimetres along its way, the first of
  +face_shifts that leaves no place of the grid within 2 cm of its cut.
* Every built thing is a closed solid of its own, wound right, made by the
  kit of `lib/mesh/`: a section swept along the track, its ends capped,
  or a column: the track's bed with its kerbs and gravel, each barrier
  run, each wall under a crossing, a bridge's deck, its edging and
  columns, a tunnel's tube, floor and portal blocks, a portal's wing walls,
  each stand's runs of
  seats and its aisles and end walls. A bridge or tunnel is its base,
  fitted to the track, and its edging laid on it, the barrier's own
  piece: along a deck's edge, round a portal's arch, its red and white
  blocks the barriers' length. Each is made only by the piece of the road
  that holds its samples, and its edges are the track's own points, never
  a straight line across a banked road.
* The land: fitted to the finished track, one height for each place
  whatever the level of detail it is drawn at. Under the track and a 6 m
  berm beside it, level with it, each place with the stretch of road
  nearest it, so round a hairpin or by a stretch back the other way one
  road's land is never held down to the other's, but at a crossing with
  the lower road; then a cutting's slope or a bank's out to where it
  meets the natural land, a cutting's top eased onto it over a shoulder,
  so its edge is a curve the land's grid follows, not a line it steps
  along; under a bridge's deck room under its
  girder; over a tunnel its earth, kept over the roof and banked down each
  side; behind a wall by the road under a crossing the road over's bank.
  Rolling hills, ridges in the hilly ones, hills rising far off to the
  horizon. The grass is colour alone: a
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
* Past the trees the land is eased flat, at the track's mean height, and
  the sky has the rest: a line of far trees on the horizon, crowns of
  rolling noise, and hills behind it, each its green into the haze,
  lib/gpu/shaders/day_sky.shader, so the land seems to go on to the haze
  for no more than a band of the sky.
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
  sharp as it is, and the hills and the trees shade it by the first. Its
  light is the way the sun's map was drawn, so a car that is still has a
  still shade: one turned with the sun each frame shimmered at its edge.
* All of it is smoothed when the GPU draws the frames, edges, grain,
  glints and shade, not only the edges of things: a frame is the
  mean of two, three or four sub-frames, passes of it each moved a part
  of a pixel its own way round the pixel's middle, and the lot turned
  half the way between two of them each frame, so in two frames a pixel
  is caught at four places, six or eight, and the eye sees their mean,
  lib/gpu/sub_frames.inc, shared by Flight, Space and Water. The line of status says how many,
  AA 4, AA 3, AA 2 or AA off.
* How much is drawn fits the machine: a ladder of rungs, (Detail) of
  lib/gpu/detail.inc, steps down as the frames go slow and up as they go
  fast: the sub-frames, the grain and sheen of the road, the clumps of
  the grass, the sun's map, how far the trees are drawn and how soon a
  chunk splits. Four sub-frames go first, then three, two are kept till
  the grain, sheen and dapple have gone, and the sun's shade, the cars'
  with it, is kept till the last. Drive keeps to 55 to 60 frames a
  second, near the 60 the GUI shows, giving up detail for it.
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
  pitch filtered out, louder and echoing in a tunnel. A sound at a place,
  a spot, fades with the distance to it and moves from side to side as the
  eye goes by, and every spot is quieter while the eye is in a tunnel. A
  crowd on each stand, each side of the road its own, cheers as the car
  comes to it, a spot at the stand's middle, the longer the stand the
  longer its cheer, the long stands by the start line the longest.
* The day: the sun, dusk, a night of stars and a full moon opposite the sun,
  and dawn, eight times slower than Flight's, so a lap is in much the same
  light. By night two headlight beams light the road ahead.

## Using it

* The toolbar: the circuit's name, any name, Enter to make it, "boring" the
  first time; the ride held still or let go on; who drives: the
  autopilot, point, or drive; the song before, play or
  pause and the song after, of the user's Jukebox favourites, the song's
  name at the end of the line of status.
  Entering the name of the circuit it is on again goes back to the grid.
* In point, the pointer over the picture: across it, the side of the road
  to pull the line to, the middle the line itself and its edges four fifths
  of the way out from the middle; up and down, the pace, all of it in the
  lower half, faster from the middle up, the harder the higher, braking
  from a little above the bottom, the harder the lower, and a band between
  to keep the speed it has. Off the picture, the autopilot's own line and
  pace.
* In drive, the pointer across the picture is the steering wheel, its
  middle straight, gentle near the middle and firmer out from it, full
  lock three tenths of the way to an edge, so a small hand steers, less
  lock the faster the car goes; the left button the throttle and the right
  the brake, and neither keeps the speed it had as the last was let go.
  Off the picture, straight, at that speed.
* The map in the top right: the plan of the circuit, the start in red, this
  car a black dot with the way it looks, and each other car a dot of its
  paint; a third of the picture's height.
* The slider under it: the time of day.
* The window's max and min buttons: 1024 by 768 and 640 by 480.

The circuit by its name, where round it the car is and whether
it is held there, who drives, the size, the music and the time of day are
kept in the
user's `drive.tre`: so a place held is there again to look at.

## How it is made

`apps/demos/drive/`:

* `circuit.inc`: a circuit of a seed, `(circuit-make seed)`, and the seed of
  a name, `(circuit-seed name)`: its kind and picks, its plan, a closed
  curve of `lib/math/curve.inc`, its bends no tighter than 15 m,
  `(curve-round)`, its height, a profile of `lib/math/profile.inc`, and
  its own: the bank, the kerbs, chevron places, gravel traps, straights,
  bridges and tunnels.
* `resample.shader`: the engine's loop read at a step, a kernel run on
  the CPU, so its pitch is the revs', each sample the mean of four across
  the step.
* `line.shader`: a pass of the car's line round the circuit, each place
  moved across the road till the line bends there as the mean of the bends
  either side, K1999 of Remi Coulom, a kernel run on the CPU.
* `chunk.inc` and `child.lisp`: a chunk of land at a level of detail,
  fitted to the track, and its trees, or a piece of the track with all its
  furniture, `(chunk-swept)`, each a closed solid of `lib/mesh/sweep.inc`,
  and the child of a `Jobs` farm that makes one. The track and its
  furniture come first, all of the seed: the tunnels and bridges, the
  walls under crossings, the barriers, the stands. The land is then the
  filler between them, deciding nothing: each sample's slab, (land-slabs),
  gives each place it reaches the road's ceiling and floor, its level,
  grade, bank and edge as they are beside the place, rising at a
  cutting's slope and falling at a bank's from the line of its edge, a
  bridge's span its room only, a tunnel's earth and a portal's cut back
  their own, the face's line dividing the cutting in front from the
  earth behind past the block's sides too; those seeds spread, (land-spread), so nowhere is the land
  steeper than its slopes and two roads' land meets with no step; the bounds fitted,
  (land-fit), and the mesh, (land-mesh), of `lib/mesh/land.inc`. Each
  chunk's grid is made +clay_reach, 32 m, bigger each way and cut back, so
  a road just past it shapes it as it shapes the chunk next to it. The
  cells no cut crosses are then made of fewer triangles, (mesh-reduce),
  each place within +land_flat, 5 cm, of its height and the coarser
  level's, the chunk's border kept so chunks meet.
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
* `handling.inc`: how a car driven by hand handles, a short step at a time,
  `(car-step)`.
* `line.inc`: the line round a circuit, the speed plan of it, and how hard a
  car pulls away at a speed, `(car-pull)`, the same for every car.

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
circuit is new answers, `(. jobs :reply_to)`, from children started again,
`(. jobs :restart)`. A child goes once it has had nothing to do for 30
seconds, a ride held still keeping none, and the farm starts another. Only the chunks and the road
whose bounds are in view are drawn, `lib/math/view.inc`.

The day, the sky and the moon are the library's, as Flight's are:
`lib/gpu/day.inc`, `lib/gpu/shaders/day_sky.shader`, and the moon's
`lib/gpu/shaders/moon_vertex.shader`, `moon_lit.shader` and its map,
`lib/gpu/data/moon.cpm`.
