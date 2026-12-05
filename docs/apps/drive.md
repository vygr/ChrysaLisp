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
  block is, and moved a few centimetres along its way, the least shift
  that leaves no place of the grid within 2 cm of its cut, else the one
  that clears the places of its mouth and leaves the rest clearest,
  (face-shift).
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
  berm beside it, level with it; then a cutting's slope or a bank's out
  to where it meets the natural land, two roads' land meeting with no
  step, the lower ceiling winning where they have no room between them, a cutting's top eased onto it over a shoulder,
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
* Shade from the sun: one map of the world ahead of the eye, 610 m across,
  drawn from the sun all one way, how far what is nearest it is, of the
  land, the road and the trees, lib/gpu/sun.inc. Each face is lit by as
  much of the sun as reaches it there: a tree's shade, a bridge's, a
  hill's, a crown's own. When the GPU draws the frames the map is a pass
  of the frame, drawn and kept on the GPU, nothing read back; when the
  nodes do, it is drawn by them. Drawn again as the eye goes 90 m, the
  view turns 30 degrees, or the sun turns. A face looks the map up where it was drawn, not brought to
  the level up, and a little out from itself, so it is not in its own
  shade. The cars are in a map of their own, near.shader, 40 m across
  ahead of the eye, 2 cm a pixel, drawn each frame as they move, when the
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
  chunk splits. Four sub-frames go first, then three; two are kept
  while the grain and dapple are halved and the sheen goes; then one, the
  grain and dapple after it, and the sun's shade, the cars' with it, is
  kept till the last. Drive keeps to 55 to 60 frames a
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
  and the child of a `Jobs` farm that makes one. How and in what order,
  below.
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

## How the world is built, in order

Each step reads only what the steps before it made, and the land comes
last: the track decides, the land is the filler between what is built,
deciding nothing. Why it is built this way is
`docs/ai_digest/land_and_structure.md`; the library calls named here are
`docs/lisp/mesh.md` and `docs/lisp/curve.md`. All of it is of the circuit's seed and the place, so
any child on any machine makes the same thing, in any order, as often as
it is asked.

### The circuit, `circuit.inc`

1. The seed: a name in lower case, its CRC-32, (circuit-seed). Every pick
   after it is of the seed, (iso-picks), so "round the bend" is the one
   circuit everywhere.
2. The plan, of `lib/math/curve.inc`: control points round a loop, a
   knot or a ring, (curve-controls), a centripetal Catmull-Rom spline made
   dense, (curve-dense), sampled every 2 m or a little less,
   (curve-resample), a hairpin's turn spread so no bend is under 15 m
   round, (curve-round), and the way along and sharpness at each sample,
   smoothed, (curve-ways). Then it is judged: no kink, (curve-smooth?),
   the crossings its kind should have, each steep enough to bridge,
   (curve-crosses), and no two parts near that do not cross,
   (curve-clear?). One that fails is made again of the next picks, a knot
   stepping down a lobe. The plan is first as all else is measured along
   it, sample by sample.
3. What each crossing is, (circuit-cross-kinds): a bridge, or a bridge
   over a short tunnel where the seed picks it and it crosses near
   square.
4. The height, its own, (profile-make) of `lib/math/profile.inc`: waves
   along it within its grade and no crest or dip sharper than 600 m
   round, then the bumps that make the road over clear the road under by
   7.5 m, 10.5 m over a tunnel, the waves made less till it is not too
   steep. The land never moves the road, so the road's height comes
   before any land.
5. Its bank, (circuit-banks), its kerbs, chevrons, traps and straights,
   (circuit-dress), the start, and its bridges and tunnels along the way,
   (circuit-structures), each clear of the crossings, the start, the
   traps and each other: a stretch of the seed's length where it is free,
   with no regard to the ground there.
6. The ground: the noise of `land.shader`, moved by the seed,
   (circuit-land), lifted so its mean along the track is the track's,
   (chunk-lift), so the land neither buries the track nor leaves it high.
   The noise is never changed: no hill is put in it for a tunnel, no
   valley for a bridge. What the track wants of the land is bounds on it,
   the carve's, and the land is the noise held to them.

### The furniture, `chunk.inc`

Worked out from the circuit alone, a value a sample, kept in the circuit,
each from those before: the samples in a tunnel and each tunnel's two
portals, (chunk-tunnels); the samples on a bridge and those with no
column under them at a crossing, (chunk-bridges); where a deck sits on a
tunnel's roof, (chunk-seats); a bridge's parapet and girder rising from
its ends, (chunk-ramps); the walls by the road under a crossing, their
tops at the deck's underside, (chunk-underpasses); the traps cut back
from the bridges, (chunk-traps); the barriers, (chunk-barriers); the
stands, (chunk-stands). Then each portal's face, square to the road,
(chunk-faces), and its wing walls, (chunk-wings), last, as a wing's end
is where the hill behind meets the cutting in front, and the cutting's
edge is the road's with its gravel, barrier and stand.

A piece of the road is 64 samples, (chunk-road): each run of furniture in
it a closed solid of its own, a section swept along the track as a path,
(path-make) of `lib/mesh/path.inc` and (sweep-along) of
`lib/mesh/sweep.inc`, its ends capped by their ears; a portal's band and
its wings swept along paths of their own, (path-frames). A solid is of
the piece's own samples only, so a run over a piece's end is two solids,
one of each piece, and none is made twice.

### The land, (chunk-land)

A chunk at level L is 32 cells each way, each 4 m times 2 to the L. For
each, in turn:

1. Its grid, (land-grid): the chunk with a place more all round, made
   +clay_reach, 32 m, bigger each way, each place the ground's height.
   Bigger so a road just past the chunk shapes it as it shapes the chunk
   next to it.
2. The carve, (chunk-carve): each sample whose slab across the road
   reaches the grid, (land-slabs), gives each place in its slab a soft
   ceiling, a cutting's, and a soft floor, a bank's: level with the road,
   as its level, grade and bank are beside the place, under the track and
   a 6 m berm past its edge, the edge its gravel, barrier and stand too,
   a line from sample to sample; past the berm the ceiling rising at 1.2
   and the floor falling at 0.7. A place takes the lowest ceiling and the
   highest floor of every slab that reaches it. Where the road is special:
   * under a bridge's span, a ceiling only, kept under its girder with
     room beneath, and no floor, so the land is a valley under it; a deck
     sitting on a tunnel keeps no room;
   * over a tunnel, its earth: a hard floor over its roof within the tube
     and a berm, 9 m over the road, its crown 7 m, its cover 1.5 m and
     0.5 m more, the roof's height kept so a skirt stops there, the earth
     banked down each side at the bank's slope, 0.7, and no ceiling. So a
     tunnel goes through a hill where the noise is that high already, the
     natural hill left as it is, and where it is lower the fit raises the
     land to the floor: a bank of earth over the tube as long as the
     tunnel, its sides falling at the bank's slope to the noise, as a tunnel
     cut and covered is;
   * by a portal, the face's line divides the land: behind it the
     tunnel's earth, in front the cutting's, none of the cutting behind.
     Over the block a hard ceiling at the earth over it; behind a wing,
     the land held to the wing's top for a cell and the wall's thickness
     and cut back from it at a cutting's slope; past the wings, the bank's
     end cut back from the cutting in front, a slope;
   * behind a wall by the road under a crossing, nothing of that road:
     the road over's bank is held by the wall.
3. The spread, (land-spread), in VP: every ceiling carried on from its
   seed rising at 1.2 a metre, every floor falling at 0.7, each place the
   lowest ceiling and highest floor of all, so nowhere is the land
   steeper than its slopes.
4. The fit, (land-fit), in VP: each height held up to its floor and down
   to its ceiling, the ceiling winning, a cutting's top eased onto the
   ground over a shoulder, (land-crease), then held between its hard
   bounds.
5. Cut back to the chunk, (land-crop), and the same made for the level
   up, a grid of twice the cell.
6. Its normals, (land-normals), and its mesh, (land-mesh) of
   `lib/mesh/land.inc`: two triangles a cell, the cells a portal's face
   crosses cut along it, below; a skirt hung 1.5 cells from each edge;
   then the cells not cut made of fewer triangles, (mesh-reduce) of
   `lib/mesh/reduce.inc`, each place within 5 cm of its height and the
   level up's, the chunk's border and where gravel or verge changes kept.
7. Its trees, (chunk-trees), on the levels that have them: a spot every
   13 m of the world, a tree there by chance of the woods' thickness, none
   on what the road carved, on steep land or by a portal, its foot on
   the triangle of the mesh under it.

So a bridge, a tunnel and a crossing in the one chunk need no rule of
their own: each sample writes its own bounds, the lowest ceiling and
highest floor win, the spread makes the slopes between, and two roads'
land meets with no step. Where two roads have no room for a slope
between them, the land is held to the lower: the place a structure
must take, a junction's, not the land's to decide.

### The cut along a portal's face

The land steps at a portal: the cutting in front, low, and the tunnel's
earth behind, high. A cell that the face's cut crosses, 5 cm behind the
face, out to its wings' reach, is cut along it into its front and its
back, each a fan of its own corners and the points where the cut crosses
its sides. Each point's height is of the one grid on its side, along the
cut, between that side's places next to it, so the land's edge along
the cut is no staircase where the cut passes near a corner; behind, the
top of what stands along the face there, the block or a wing,
(land-edge), so the land meets the wall's top. The step between is
closed by a wall of the land, which the block and its wings hide, and
left open across the mouth. Past the wings' ends nothing stands, the
carve has the land run on from the cutting to the bank, and the cut
makes no step there: its point is on the cell's side as the grid has
it, as where the cut ends in a cell, the next cell taking it as a corner
more. No point is made a hair from another: a step of less than a
centimetre is welded, a place of the grid within a centimetre of the cut
is on it, its two points there, and the face is moved a few centimetres
along its way, (face-shift), so its cut keeps clear of the grid's places
where it can. Its walls are lit by their own
normals. The cut's points keep their own height as the level up's, as
that level has the same step along the same face.

### Chunks that meet

* Every value is of the seed and the place, never of the chunk or its
  cell: the carve gives each place what the road wants there, and the
  grid is made 32 m bigger and cut back, so a slope from a road outside
  the chunk is in it as in the next. The heights either side of a border
  are the same to the millimetre.
* The reduce keeps every place of the chunk's border.
* A cut's point on a cell's side is of that side and the cells either
  side of it alone, so both chunks make it the same, the grid's place
  more all round reaching past the border.
* Where a chunk meets a coarser one, its places between the coarse ones
  are not on the coarse edge: a skirt hangs from each edge, never into a
  tunnel's tube, so there is no crack to see through,
  and each vertex is brought to the coarse shape as it goes off, below.

### One child a job

The app keys each thing it asks for: a land chunk by its level and place,
a piece of the road by its number, a tree's mesh by its kind and level,
and asks for a key only while it knows nothing of it. The farm, `Jobs`
of `lib/task/jobs.inc`, gives a job to one child; a child that dies or
says nothing past its patience is started again and its job given out
again, and an answer from the child it replaced is left alone,
(:answered), so one answer is taken a key and nothing is drawn twice. A
chunk let go of past the budget, 160 MB of meshes, the furthest the view
does not want, is asked for again if wanted again, and made the same. A
new circuit sends the answers to a new mailbox, (:reply_to), and starts
the children again, (:restart). The circuit itself is made first by a
child, and every child makes its own copy of it from the seed as a job
first asks, keeping the last eight.

### Levels of detail

* Seven levels, 128 m to 8 km a chunk, the four of the top level round
  the middle. A chunk is drawn as its four finer ones when its nearest
  edge is within 1.7 times its size of the eye, the Detail ladder
  changing that, so every place of its four is at least as far.
* What draws a square is its four if all have come, else itself, else
  the finer ones made already, (land-made); a chunk split but not yet
  whole is asked for too, from level 1 up, to cover the gap. There is
  never a hole.
* Each vertex has the level up's height and normal there: on one of its
  places its own, between two along a row, a column or the diagonal its
  cells are cut on, their mean, as its triangles have it. `land_vertex.shader`
  brings it to them, from 0.6 to 0.95 of how near the level up is split,
  (land-morphs), `land_morph.shader`'s (morph-blend) (morph-place)
  (morph-facing), so by when the coarser chunk takes its four's place
  they are its shape, and nothing pops.
* Past the levels with trees the land is eased flat to the track's mean,
  (land-flat), and the sky has the rest.
* The sun's map draws the land brought to the level up as the view does,
  as seen from the eye it was drawn from, so a shadow does not jump as a
  chunk changes level.
* Trees on levels 0 to 2, each kind's mesh at each level made once,
  (Mesh-iso), every tree of a kind of a chunk an instance of it.

### The vector graphics

The map in the top right is the vector library's, `gui/path/lisp.inc`,
`docs/reference/vp_classes/path.md`, filled on a canvas, (:fpoly),
`docs/ai_digest/rasterization.md`: the road and its edges stroked with round
joins, (path-stroke-polyline), the kerbs and dashes with butt caps, the
cars' dots arcs, (path-gen-arc), the panel a rounded rectangle,
(path-gen-rect). The 3D kit's paths, `lib/mesh/path.inc`, are frames along
the track for what is swept, not the vector library's.

### How its meshes are checked

* The measures are `lib/mesh/check.inc`'s, `docs/lisp/mesh.md`: spikes
  and horns steeper than the land's slopes, (mesh-steep); knife edged
  crests, (mesh-folds); vertices a hair apart and slivers, (mesh-hairs);
  points over or under their grid, (mesh-overshoot); holes,
  (mesh-open-inside); doubled edges, (mesh-edges); triangles turned against
  their normals, (mesh-misturned).
* The land scanner makes every land chunk along a circuit at levels 0
  and 2 and measures each, a line a fault: its kind, the circuit, the
  level, the chunk, the place and the value, the place classed by where
  it is, by a portal, by a crossing, by the road or out on the slope;
  with them land in a tunnel's bore by its face, and the heights either
  side of each chunk border compared to the millimetre.
* It is run over thousands of circuits at once, sessions in parallel,
  overnight, a fault looked into as it shows and a fix kept by its counts,
  `docs/ai_digest/land_and_structure.md`.
* A place is seen as the app draws it: Drive saves what its last frame
  saw to `drive.tre`, :eye :look :up :right :spread :size :at :sample
  :land, so a view can be rebuilt, and a circuit and a ride set there
  are opened on a hidden desktop and the window grabbed, the user's
  screen untouched.

## How a frame is drawn, in order

What is built is drawn by `app.lisp`, a frame at a time, on the GPU or
by the nodes, `lib/gpu/render_farm.inc`, `docs/ai_digest/render_farm.md`.
Each step uses what the one before it found.

### What is wanted, and asked for

1. The ride goes on: this car, the others, the eye 6.5 m behind and
   2.1 m over this car, looking 20 m ahead of it, the day's light,
   (day-now) of `lib/gpu/day.inc`, eight times slower than Flight's.
2. The land's tree, (land-cover): down from its four roots at the top
   level, every chunk whose nearest edge is within split_at times its
   size of the eye split into its four, (land-split?); then up it,
   finest first, what draws each square, its four if all have come, else
   itself, else what of it has, (land-made). A chunk not known is asked
   for. Levels of detail, above, says why this leaves no hole.
3. The farm's order, (job-far), each frame, as the eye moves on: the
   circuit first, then each kind of tree's meshes, then every piece of
   the road, few and wanted all the way round, asked for the once as the
   circuit comes; then the land, all of it ahead of the eye nearest
   first, before any behind it.
4. The meshes kept are held under +cache_most, 160 MB, (chunks-trim):
   the land furthest from the eye that the view does not want let go of,
   never one it draws, or it would be asked for again at once.

### What is drawn of each thing, and how fine

* The land: each chunk the tree draws whose box is in the view,
  (view-box?) of `lib/math/view.inc`, of the sides of the view,
  (view-sides). Its own level of detail is its level, Levels of detail
  above.
* The trees: four kinds, conifer, broadleaf, poplar and bush, each a
  field made a mesh by (Mesh-iso) at three levels, sampled 13, 5 and 3
  across, +tree_sizes, made once a circuit by the farm. A chunk of level
  0 to trees_to, 2 at the top rung, draws its trees, each kind's mesh at
  the chunk's level drawn as every tree of that kind in it, an instance,
  (definstance) in `tree_vertex.shader`: where its foot is, its size,
  turn, tint, lean. So trees reach as far as the level trees_to is drawn,
  some 1.7 km, and come in with their chunk. Each vertex of a crown has
  its place and normal on the crown a level coarser, and the vertex shader
  brings each tree to that shape by its own distance, over the same
  stretch the land is brought to the level up, so a chunk's trees are the
  shape of the coarser chunk's as they change places.
* The road: no levels of detail. A piece, 64 samples, +road_piece, is the
  one mesh, drawn whole when its box is in the view; there are few, and
  the road near the eye is what is looked at.
* The cars: each mesh, a body and a front and a rear wheel, at three
  levels, `car.inc`, +car_levels. A car is drawn within +cars_reach,
  1.5 km, and no more than 3.5 m outside a side of the view, +car_seen;
  its finest within +car_fine, 40 m, its next within +car_coarse, 160 m,
  its coarsest past; this car always its finest. Every car's piece of a
  mesh is an instance of it, all of one mesh one draw.
* The sky and the moon, last.

### The passes

When the GPU draws the frames, a frame is passes, each a picture, in
this order:

1. The sun's map, only in a frame that draws it again, (sun-update): once
   its middle, 293 m ahead of the eye, +sun_ahead of +sun_size, has
   moved +sun_moved, 90 m, the view has turned, its way's cos under
   +sun_looked, 0.866, some 30 degrees, the sun has turned, its way's cos
   under +sun_turned, 0.99996, or +sun_every, 3 s, has gone; never with
   the sun lower than +sun_low. Its back a few metres behind the eye, no
   pixel of it spent on what is out of view, and drawn again as the view
   turns before what it turns to is off it. 4096 pixels across 610 m,
   some 15 cm a pixel, 1500 m deep,
   (sun-lens) of `lib/gpu/sun.inc`, its middle moved a pixel at a time
   so a still world's shade does not crawl. In it: the land within
   610 m of its middle, each chunk's trees, the road there. The land is
   drawn brought to the level up as the eye then saw it,
   `land_morph.shader`, and the eye kept with the map, sun_eyes, the last
   four, so the view looks its shade up where that land was drawn and a
   chunk changing level does not move its shade. It is a pass of the
   frame, kept on the GPU, nothing read back.
2. The cars' map, `near.shader`, each frame the sun's is on: the cars
   alone, 2048 pixels across 40 m, 2 cm a pixel, 120 m deep, its middle
   18 m ahead of the eye, its back 2 m behind it, lit the way the sun's map was drawn, not the sun's now, so
   a still car's shade is still.
3. The sub-frames, as many as the rung says: each the whole scene, sent
   the once, `lib/gpu/sub_frames.inc`.
4. Their mean, drawn over the frame, `lib/gpu/shaders/frames_mean.shader`.

The scene is in this order: the land, each level's chunks together so a
level's inputs are packed the once; then the trees, so the land in front
hides those behind it first; then the cars; then the road; then the
moon and the sky, behind all of it. It is cleared to the haze's colour.

When the nodes draw the frames there are no sub-frames and no cars' map:
the frame is drawn in strips by the nodes of the machine, and the sun's
map by a render of its own, two pictures, one drawn while the other is
read, (Sun-map) of `lib/gpu/sun.inc`.

A frame is begun only when the last is whole, and no sooner than its
own work times +pace, 4, after the last began, 2 when the GPU draws, so
the app's task leaves the rest of its node to the others.

### Smoothing, the sub-frames

A frame is the mean of up to four sub-frames, +sub_frames_most, each the
whole scene moved by the GPU a part of a pixel, (gpu-frame-jitter),
round a ring 0.35 of a pixel from its middle, +sub_frames_reach, the ring
tilted +sub_frames_tilt; on each odd frame the ring is turned half the
way between two of them, (sub-frames-turns), so in two frames a pixel is
caught at twice as many places and the eye sees their mean. As every
pass is all of the scene, whatever changes within a pixel is smoothed:
edges, the road's grain, the sheen's glints, the grass's dapple, the
edges of shade. The sun's and the cars' maps are read moved the same as
the sub-frame, (jitter), so the edges of shade are smoothed too. The
morph is the same in every sub-frame, of the eye, not of the pixel, so
it adds nothing to smooth. The line of status says AA 4, 3, 2 or off.

### The ladder of detail

How much is drawn fits the machine, (Details) of `lib/gpu/detail.inc`:
two ladders, the CPU's, what building a frame takes, and the GPU's, what
a pixel takes, and only the one holding the frames back moves, keeping
them between 55 and 60 a second, +detail_under and +detail_over. It
starts at the least, steps up as the frames are fast, and the rungs it
ended on are kept in `drive.tre`. A new circuit holds it a few seconds,
(:hold), while its world is made.

The CPU's, +cpu_rungs, each trees_to and split_at:

| rung | trees on levels | split at |
|------|-----------------|----------|
| 0    | 0 to 2          | 1.7      |
| 1    | 0 to 2          | 1.4      |
| 2    | 0 to 1          | 1.4      |
| 3    | 0 to 1          | 1.15     |
| 4    | 0               | 1.15     |

The GPU's, +gpu_rungs, each the grain's reach, the sheen, the dapple's
reach, the sun's shade, and the sub-frames:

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

(detail-set) sets them. A smaller split_at splits chunks nearer, so
fewer of them, and the land and the trees are brought to the level up
nearer too, (land-morphs) being of it; fewer levels with trees draw
fewer and nearer.

