# Trench

`Trench`, in the demos, is a run down a trench cut round the inside of a ring
battle station, drawn by the GPU through shaders written in ChrysaLisp's own
shader language. A framework for a corridor shooter: the trench, what is on
it and in it, and how a craft is flown down it, each a piece to take and
build on.

This is its design, agreed step by step with the checklist of a 3D demo:
the large picture, the base and how it is drawn, what is put on it, how it
is loaded, its levels of detail, the vertex and pixel shaders, the switches
and the textures. What is built is marked as it comes.

## What is built

Stage 1 and parts of 2, 3 and 4, the rest as the design below has it:

* The ring, 24.6 km round, and the trench straight round it, 37.5 m wide
  and 35 m deep, of the name typed, the seed: 192 chunks of 128 m made by
  a farm of children, the nearest ahead first, `ring.inc`, `child.lisp`,
  `jobs.inc`. Its section varies along by stretches of the seed: walls set
  back above a ledge, bevels where wall meets floor, a gutter down the
  floor, ribs every 16 m; each edge's plates counted from its own end, a
  wall's by its depth and a floor's by across, so where one stretch meets
  the next the plates meet square. A chunk is some 2,000 triangles, 9 ms.
  Each chunk with its buildings, by its seed and number, and the shafts,
  the hub, the turrets, the fighter and the rocks, by what they are, is
  kept, `lib/files/cache.inc`, with the files whose code makes it, their
  shaders too, so it is made the once, by one child, and read back by the
  rest and every run after: a chunk 264 KB, a trench some 50 MB, Trench
  keeping 1 GB under `cache/trench/`.
  A new name has the farm's answers sent to a new mailbox and its children
  started again, as Drive's, and its chunks numbers of their own, so none
  of the last trench is drawn in it. No tree of levels yet: every chunk is
  its finest; to measure.

* Furniture of the seed, clear of the spokes: bridges, a deck from over the
  lip down to its depth; catwalks wall to wall with rails, which a bolt or
  a bomb brings down; juts, a block out of one
  wall reaching 40% to 65% of the way across, from 18 m over the lip to
  the floor, over which the craft can not fly, or a block between, to go
  round, over or under; chicanes, two juts from over the lip to the
  floor out of either wall 140 m to 190 m apart, each just past the
  middle, to weave round; and pillars 4 m to 7 m wide near the middle,
  from over the lip to the floor, to pass either side; two of those that
  stand never in chunks side by side nearer than 220 m, so there is always
  a way through. Each crossing
  knows how far along it is, its depths and how far across it reaches,
  `(ring-crossings)`. Sixteen spokes, each a foot
  of four box legs leaning in to a knot 240 m up, a beam over the lip, and
  two braces across the trench, a slot of the seed's depth between them;
  a shaft from the knot to the hub. All made of `lib/mesh/member.inc`'s
  box sections and tubes, faced with panels.

* Light: the sun in the trench's own frame, the seed's, 25 to 55 degrees
  up and within 60 degrees of square across the trench, from the left or
  the right and ahead or behind, so a wall always throws its shade in and
  the fronts of the buildings ahead may be lit or not; every stretch lit
  the same way. The sky, Space's, `lib/gpu/space_sky.inc`, fixed in the
  world, the Pillars in the ring's plane. The trench's own shade
  worked out in the shader, a place lit if its way to the sun leaves by
  the mouth, `trench.shader`; the shade of what stands in the trench and
  on the face, the bridges, braces, spokes' feet, buildings and shafts, by
  the sun's map, `lib/gpu/sun.inc`, a pass of each frame the GPU draws,
  600 m across and 4096 pixels, from 60 m behind the craft, where its
  shade fades in, to 540 m ahead, the chunks
  near and the shafts drawn into it by `trench_sun.shader`, and the
  catwalks, turrets, fighters and rocks from 100 m behind to 640 m ahead
  by `lib/gpu/shaders/part_sun.shader`, none on the CPU. The parts, turrets, fighters,
  rocks, catwalks and the beacons' brackets, are shaded by the map too,
  `part_shade_vertex.shader` giving `turret_lit.shader` where each is in
  it: a turret's head shades its base, and a fighter passing a building
  goes into its shade; the sun off the lit wall on the shaded one;
  rows of wall lamps and their pools; lit windows; amber warning beacons
  whose beams turn, their light sweeping the walls and floor, not yet
  their shadows. Plates of a hash of their number, seams faded to their
  plate as they grow smaller than a pixel. Each plate one of sixteen
  designs of a sheet baked once by `bake_panels.lisp` and
  `lib/gpu/shaders/panels_bake.shader`, `data/panel_bump.cpm` and
  `data/panel_paint.cpm`:
  bevels, recesses, vents, hatches, bolts, rivet rows, scratches and
  warning stripes, mirrored or not by the hash; the bump bends the face
  every light sees, the sun's bounce off the lit wall and the shade's
  fill too, brighter facing up out of the trench, so the plates show
  their relief in shade, the paint tints it, and the GPU's smaller copies of
  the sheet fade both to a flat plate far off. Each plate of a family of
  colour, the steel, bluer, warmer, darker or lighter; over them all
  tarnish by noise of the place, never repeating, as Drive's trees are
  tinted: blotches lighter and darker, browner and bluer, and finer
  streaks, each gone as a pixel grows near as wide as it is. One plate
  in sixteen polished, plain and dark, the sky in it where its way sees out
  of the trench, the station's dark where it meets the ring's far side,
  down in the trench the wall across where its way meets it, lit by the
  sun if the mouth lets it in, the lamps' pools and the dim light;
  the rest dull, a little sheen only at a glance. Out to a quarter of
  the ring, faded into the dark.

* The craft is not drawn: the view is its cockpit's.
  The autopilot wanders all of the section, wall to wall and from low in
  the trench to over the lip, two swings of the seed's along the ring,
  `(wander)`. Over the face or in the trench it picks by what is left to
  shoot ahead, out to 800 m, each the nearer the more, `(targets-ahead)`:
  the marked buildings standing, a green one not called, against the live
  turrets and standing catwalks, each 2.2 times as much, so a lap of none
  blown up is flown as long over the face as in the trench at the normal
  level, 61% over on easy and 29% on hard. It picks by chance as they
  weigh, never more than 85% sure, and keeps to it for 400 m to 800 m,
  `(auto-over?)`, so the denser parts ahead are attacked first, and as
  they are blown up it comes back on later laps to where things stand. What crosses the trench ahead, `(ring-crossings)`, 480 m on
  the autopilot, is put in groups, those within 30 m along one, and each
  group cut out of the section, leaving boxes free above, under and
  either side of it, kept 4 m above or under and 7 m beside; one that
  would leave no box free starts a group of its own. From the furthest
  group back to the nearest, where it would be is moved into the free box
  of each nearest it, so it lines up for what is further while it clears
  what is nearer, each box the one nearest both that and where the craft
  is now, so a plan holds while the craft wanders; at the nearest only a
  box it can get to before it is there, 7 m across or up for each 100 m
  on. On rails, while you shoot, the height is yours: three trails, 8 m
  over the lip, 7 m under it and 6 m off the floor, the one the pointer
  stays in for 0.6 s picks, the top half of the picture over the lip, so
  a far shot lined up up the curve keeps it there, the quarter below
  under it, the bottom quarter the floor; while the guns are held, a bomb
  is launched or for 0.5 s after either the pointer picks none, so
  shooting never takes it off its trail. Across it is the wander, drawn
  0.6 of the way to where the pointer has been across over the last
  second, firing or not; what crosses is cleared first, the box nearest
  the trail. The
  throttle, the arrow keys, W and S, or the wheel, 140 to 200 m/s, back to
  cruise let go. Seen from the cockpit, which holds the far point, the
  trench's middle 1300 m ahead at the craft's usual depth, where it is in
  the view, so moving changes only where the craft is in the trench. The
  toolbar's first button, or Esc, holds the flight and lets it go: held, the engine
  is silent, and a second on it stops drawing, till what is seen is changed. Where the craft
  is, how fast and whether it is held are kept with the name, so the app
  opens there, and a new name starts the run again. So is the station:
  the turrets blown up, the catwalks broken, the targets fallen and the
  hits on those standing, the ports hit, `(station-saved)`, put back only
  for the same name and level; Enter on the name, the same or new, starts
  that station again from the start with all of it whole.

* The station's face either side, blocks and towers of the seed, standing
  over the walls ahead as the ring rises, a city up the arch, a mesh of
  their own beside each chunk's. One in five is marked, half of them a
  target, its sides banded in pulsing red, a band for each hit it has
  left, one and one more for each 12 m of its height; each hit sparks and
  takes a band, remaking that chunk's buildings, and one passed not blown
  up has all its bands back once it is behind, however many it takes. The
  other half are marked green, two bands, never brought down by the guns
  or a bomb but painted for our orbital fire: a hit sparks and takes a
  band at any range, and the last band taken, or a
  bomb landing near, calls it down, `(orbit-call)`, its bands gone, once
  the fire called would be seen landing, 0.8 s later, from where the
  craft will be then at its speed now: the building's near end ahead, the
  nearest of it to the side and up or down within the view's spread for
  how far ahead that is, the frame's shape, `(call-seen?)`, so whatever
  the speed it is called only to be seen; then or as soon as it
  would be while it is ahead: four yellow bolts, white hot at their heads,
  from 1 km up and 300 m aside that bring it down as a bomb does, once
  called, seen or not as it lands. One passed with bands taken and none
  called, part painted or painted and never seen, has them all back once
  it is behind; only those the fire brought down stay down. The rest stand, a bolt ending on them as on a wall. Its last
  hit, or a bomb within 70 m, blows a target up: a flash eight times a
  bolt's that lights all round it a while, blasts up its height and ten
  more through it and above, their debris three times as big and fast,
  Space's buoy gone nuclear and a great blast heard from 2 km; then it
  sinks into the face in 1.2 s, shaking, fire bursting from what still
  stands, `trench_vertex.shader` moving its own mesh, and a dark stump is
  left.

* Turrets of the seed and the level: on the walls anywhere from 5 m to 30 m
  deep, but under a ledge where the wall over it is set back, and on the floor,
  flown round as what crosses the trench is; and now and then a battery in a
  chunk's place, four in a line across the floor or a block of two by two on a
  wall. A base square to its wall or the floor and a head,
  `parts/turret_base.shader` and `parts/turret_head.shader`, its sensor's eye
  red: at rest it looks out and a little back up the trench; from 650 m it
  turns to the craft, at 50 degrees a second, leading it, and fires only on its
  mark, within 4 degrees, from 520 m to 70 m, while it can see the craft down
  the trench, `(ring-sight?)`, its muzzles hot after. The craft fires back,
  yours with the space bar or a button held, from each wing in turn; on the
  autopilot at the nearest it can see of the turrets, the catwalks and the
  targets ahead, a target counted 0.3 as far as it is over the lip, 0.8 as far
  20 m down or deeper, so it takes the buildings most of the time, and a
  building counts as near as its hits left of all it takes, and one more, so it
  finishes those it has hit; the one it last fired at counts nearest of all, so
  it is finished before any other while it is in sight. A stray rock and a
  salvo's bolt it leads, aimed where each will be as the bolt gets there,
  `(lead-at)`. It saves its charge: under 15 in a hundred it fires only at
  salvoes' bolts till the charge is back to 60, so it fires in bursts; and what
  is within a bomb's reach of where a bomb is sent, or is kept for one, it
  leaves to the bomb. A target building with another standing before it on the
  line to it, `(sight-building)`, is passed over for the next; a green one it
  paints only from 500 m and while its fire called would be seen landing. A
  bolt is a streak never thinner than a few pixels, white hot at its head, and
  the nearest four light what they pass in their own colour, the trench, the
  ring's face and its buildings, and the nearest four flashes and blasts and
  bolts of our orbital fire theirs, apart so a bomb's or the fire far off is
  lit however many bolts fly near, `(bolt-lights)`, `(bolt-colour)`; how they
  look, light and fly is the library's, `lib/gpu/bolts.inc` and
  `lib/gpu/lights.inc`; the trench's walls stop them, `(ring-solid?)`, and what
  crosses it; each flashes where it hits. One that hits a turret's head blows
  it up, its base left blackened, one on the floor then flown over as low as
  its base, a flash, and its debris: shards, spinning triangles of bright metal
  that glint as they turn, and sparks. One that hits the craft flashes its
  shield.

* Debris, all of it, is two draws, the library's sparks, `lib/gpu/sparks.inc`,
  over its particles, `lib/gpu/particles.inc`: every shard flying an instance of
  the one shard, every spark of the one streak, the library's vertex shader
  moving each from where, how fast and when it was thrown, a shard turned by its
  spin, a spark a streak along its way that fades, `debris_lit.shader` lighting
  them; the app only adds a blast's pieces. A thousand pieces were a thousand
  draws, a frame's CPU 12 ms of their packing and the rate in the 20s and 30s on
  an Apple M4 at 1024 by 768 when targets fell; they are now two, and the rate
  holds near 60.

* Nothing blows the craft up, a framework with no score nor shields: a
  hit flashes the view, and the run goes on.

* The guns and the bomb each have a charge, `lib/gpu/charge.inc`, a shot taking
  6 in a hundred of the guns' and a bomb a third of the bombs', coming back only
  once firing stops a while, the guns' in 3 s from empty, the bombs' in 12: held
  down the guns are spent in under two and a half seconds, so single shots aimed
  pay. A bolt goes from its gun to the first thing under the sight that a bolt
  can hit, `(sight-shot)`. Each a bar along the top of the view, the guns' in from the left, the
  bombs' from the right, red to a quarter, amber to a half, green over.

* The port, just before the lap's end where the run began: a dark hatch in
  the floor, its rim raised, its heart glowing and pulsing, the furniture
  kept clear of it. From 2 km out it shows as it comes: a beam of its
  light 500 m up out of the trench, glowing as a bolt does, `(port-beam)`,
  four corners round it on the view,
  the same size however far, and how far it is on the status line. The
  bomb is its weapon: launched from under the nose by a press of the
  right button or by M, one a press, a quarter of a second apart at
  least, as many flying as the bombs' charge pays for. It lands where the
  sight is, or on the building nearer on the sight's way, never further
  than 1.9 km, about three quarters of the way up the view where the
  ring curves up ahead, and none at all at what is further or at the sky.
  Its arc is worked out to land there, `(bomb-arc)`, the fall's pull out
  from the ring's axis, never steered: the port is missed as easily as
  anything. It is thrown at 300 m a second, faster beyond 600 m, so one
  sent far is not lobbed too high nor long. The autopilot flies one at a
  time, but at the port even with one flying: as the port comes 300 m to
  150 m ahead; while it has a bomb to spare for the port, and not from
  2 km before it, where the port is shown, so none is still flying as it
  comes, at a turret ahead with two more within 30 m of it, a cluster,
  aimed at their middle; and over the trench at the nearest marked
  building it can see from 800 m, beyond its guns, out to the bomb's
  reach, aimed at its face a third of the way up so the lob is seen, a
  green one only if our orbital fire it calls as the bomb lands will be
  seen landing, so far off. Either it launches only on an arc clear of the walls, the
  buildings but the one it is sent at, and what crosses the trench where
  it passes it, `(bomb-clear?)`, and its guns leave what is within a
  bomb's reach of where one is sent. It goes off where it lands, or
  sooner where it hits or passes near a target, a great
  blast that blows up all within 70 m, its debris thrown from all over
  it: turrets, lamps, catwalks, targets and salvoes' bolts, and the
  port, which is counted. Its launch is Space's, `media/sounds/engines/launch.wav`, its
  blast Space's buoy gone nuclear, `media/sounds/explosions/boom.wav`.

* The engine, `media/sounds/engines/thrust.wav` played at the pitch of the speed
  with its echo off the walls, `lib/media/loop.inc`, louder as the speed
  changes, a surge as it quickens or slows, fading as it steadies. The shots
  recorded lasers, `media/sounds/weapons/`, the craft's, the turrets' and the
  salvoes' coming in; a turret or fighter blown up one of five explosions of the
  middle size at random, a lamp or a salvo's bolt one of the small; hits and
  blasts the tree's recordings too, `sounds.inc`. Each fighter a fly-by,
  `media/sounds/engines/flyby_1.wav` to `flyby_3.wav`, the next of the three to
  each so those of a wave differ, `(fighter-flyby)`: started as long before it
  passes the craft as the fly-by takes to be loudest, by how fast the two close,
  250 to 720 m ahead, as loud as it is near the craft as it passes, moved to its
  side as it goes, `(fighter-heard)`, and stopped as it blows up. The music
  toolbar, the user's Jukebox favourites.

* Now and then a salvo comes at the trench a way ahead, from out of the
  sky above and to a side: fat red bolts coming down to places marked red
  on the floor, pulsing as they come, a glow about each as about every
  shot, one lane across left clear; each a
  blast as it lands, a hit near the craft, and each to be shot down on its
  way. The autopilot slides over to the clear lane, on rails too.

* Fighters, of our own design, `parts/fighter.shader`: a core, a thick
  ring of a wing round it and three stout struts, pale and lit a little of
  themselves, `own` of `turret_lit.shader`, so they are seen in the
  trench's shade, each leaving a trail of glowing specks, the library's
  particles. Now and then a wave comes from 3 km ahead, more often the
  harder: a pair head on down the trench, weaving, or two to four low over
  the face on a side, 28 m out from the lip and 16 m up, among the
  buildings, more often so while the craft is over the lip. Those over the
  face mostly go over the lip into the trench one after another as they
  near, 600 to 1100 m ahead, if the craft is in it then; else they pass
  beside it. Each finds its way as the craft does, `(plan-way)`, the
  craft's planner made a function both use: down the trench past what
  crosses it, over the face past the buildings ahead, 600 m on, each a
  thing that crosses from its roof down; they turn more stiffly than the
  craft, and one that would still be in a building is lifted over its
  roof. They fire at the craft from 900 m in while they can see it,
  green bolts, the craft's blue and the turrets' red, all white hot at
  their heads, each aimed at a
  point 25 to 50 m straight on ahead of the craft, most of them near,
  the library's `(bolt-mark)`, where that will be as
  the bolt gets there, round the ring, so wherever the fighter is, left,
  right, above or below, its bolt cuts across the craft's sight in front
  of it, `(fighter-aim)`, one in eight at the craft itself; they are
  heard
  coming, each its fly-by; shot or caught by a bomb one goes up in a great
  blast, `(fighter-burst)`, its fly-by cut off.

* Stray rocks, two to four together, come in now and then out of space
  and cross the ring straight in 16 s, tumbling, over the station 150 to
  500 m ahead of where the craft will be, mostly low; 20 to 60 m across,
  pale, shedding dust as they go, Space's grains of rock, small, now and
  then one from half the rock's width behind its middle, falling behind
  and fading over 2.5 s, set apart across, along and up,
  never down, and each its own size higher, so none passes into the
  station. Two in five dive at it, and one that touches the face, a
  building, the trench's walls or floor, `(rock-down?)`, bursts into
  grains of rock as Space's rocks do, puffs of `lib/gpu/particles.inc` lit
  by its `(grain-vals)`, 160 of them as big as it is, going on the way
  it went and thrown out each its own way, a few fast and most slower,
  and a flash, nothing of the station hurt, `(rock-burst)`; shot, the
  same. The fighters' trails are puffs facing the eye, soft glows seen
  through, the library's `puff_lit.shader`, so a fighter behind one shows,
  left half a puff apart all along the way each went, `(particle-trail)`; a
  bomb's are discs square to the way it flew.

* How hard, the toolbar's easy, normal and hard, kept: how often the
  turrets fire and the salvoes and the fighters come, and how many
  turrets: of the seed's chunks with
  turrets, more with two the harder, and clusters of three, a quarter of
  them on the floor, and more batteries, `(ring-turret-count)`; for the
  seed "101" 94, 179 and 401, its batteries 8, 23 and 49.
  A level picked is taken up when the run is next started, the station
  from its start, all of it whole. The trench of a seed, its shape and
  what crosses it, is the same at every one.

* The toolbar's bars each the other colour from the one before, the first
  the other from the row's.

* The GPU's ladder of detail, `lib/gpu/detail.inc`, stepped each second
  to keep the frames between 28 and 50 a second and kept: four sub-frames
  at the top, `lib/gpu/sub_frames.inc`, then three, two and one; below
  them, `+detail_rungs` of its own, the first, `+parts_plain`, the parts no
  longer shaded by the sun's map though they still cast their shadows,
  shown on the status line as less 1. An Apple M4 holds four sub-frames
  at 1024 by 768 on hard; an Intel MacBook's GPU one or two. A CPU alone is
  not what this is for: the shaders run on one, but a 3D demo is the GPU's.

* The window's max and min buttons: a size up or down of three, 16 by 9,
  854 by 480, 1366 by 768 and 1706 by 960, the one it was left at kept;
  a wider view sees more to the sides, as tall, nothing stretched. A
  size the screen has no room for is made smaller, its shape kept, the
  title and toolbar on it and its border off, `(view-room)`, and fitted
  again as the GUI is resized.

* Not yet: the tree of levels and the morph, the rim, the bake of light
  and the beacons' shadows, and the dive.

## The large picture

* A ring battle station, of our own design, fixed in space: it does not
  spin, so the sun and the sky are fixed to it. Round its inner face, along
  its middle, runs the trench, the station's main conduit, to its reactor.

* A run is one circuit, 360 degrees: a dive from space through the ring's
  open side to the entry point, all the way round, and the port to hit with
  missiles just before the entry. Half way round the port is straight
  overhead, across the ring.

* The ring is 24.6 km round, a radius of 3.9 km: 192 chunks of 128 m. At a
  cruise of 170 m/s, 140 to 200 by the throttle, a run is some two and a
  half minutes. On the inside of a ring the surface curves up, so there is
  no horizon: the trench ahead rises, 120 m at 1 km, 490 m at 2 km, and is
  seen out to a quarter of the ring, 6.2 km, 45 degrees over straight ahead,
  where it fades into the station's dark against the sky.

* A trench has a name, any name typed in the toolbar, Enter to make it, as
  Drive's circuits have: the name is its seed. The name, the difficulty,
  the view, the music and the detail are kept in the user's settings, so
  the app opens on the trench last flown, and a name and a difficulty told
  to another is the same run for them.

* Every run is made from a seed and a difficulty: the trench's chunks, what
  is on them, the spokes, the turrets, the targets, the salvoes. The same seed is the same run.

* Sixteen spokes join the ring to a hub at its middle, one every 1.5 km,
  12 chunks apart. Each lands astride the trench on legs, a bridge whose legs
  carry on up, braced, into one shaft to the hub: a gauntlet of braces to
  thread, turrets on its legs and deck, gun platforms up its shaft that
  fire down the trench as a craft comes to it. The hub is straight up, seen
  only when the view turns up: the dive, a roll, the pull out.

* The station's inner face beside the trench is military: gun batteries,
  hangar bays the fighters launch from, barracks, reactor spires, sensor
  masts, radiators. Close in the trench's walls hide it; further ahead the
  ring has risen enough for it to show over them, 50 m to the side from
  1 km ahead, 200 m from 2 km: a battery is a target, and a threat, only in
  that window.

* The sky is Space's: one map of the nebula, the Pillars and the stars,
  shared from the library. Out of it now and then comes a barrage, bolts
  slow enough to see that strike the trench ahead, the places marked as
  they come down.

* Stray rocks out of space, now and then, to shoot.

* The craft is held in the trench by its autopilot. Two modes, the
  buttons in that order:

	* the autopilot flies it all, and picks targets and fires: the demo
	  playing itself, a fish tank;

	* it flies, you shoot, on rails: the autopilot flies it on the trail
	  you pick, over the lip, under it or on the floor, clearing what
	  crosses, and the player aims with the pointer, the left button
	  firing and the right a bomb; a hit only flashing its shield.

	Flying by hand was tried and taken out: down a trench at 170 m/s with
	what crosses it every few hundred metres it could not be flown.

	The throttle is limited, 140 to 200 m/s, back to cruise when let go:
	slow to drop under a bridge, quick to clear a burst or a barrage.

* The view is the cockpit's, its far point fixed in the view.

* The craft is seen only from its cockpit, its four guns at its wing tips.
  The fighters, of our own design, meshes of fields of the shader language
  as Flight's craft are: small, quick, a shape known at a glance down the
  trench, a sound of their own.

* The guns, their bolts and their light, and their sounds, are the heart of
  it: turrets that track, their barrels kicking, their flash, the heat left
  in them; bolts that light the walls as they pass; hits that throw sparks
  and spinning shards of metal; wrecks left as stumps and scorch.

## The trench

* Trench first, as Drive is track first: the trench round the whole lap,
  straight round the ring's middle, its section varying along by the seed,
  is made first, and nothing after it changes it. All else is fitted to
  it: the spokes' feet astride it at every 12th chunk, what stands on the
  face beside it. A chunk reads the trench, never another chunk. In order: the ring and the
  trench round it, the track; then the furniture picked to it; then the
  detail filled in, the station's face outside the trench made to meet its
  lip, as Drive's land meets its track, never the trench made to fit it.

* A chunk, k of 192, is made from the seed, k and the difficulty alone, by
  a child of a farm, in this order:

	1. its piece of the path: straight or a bend, how sharp;

	2. its section along it, `lib/mesh/sweep.inc` along `lib/mesh/path.inc`:
	   the floor, the walls, a strip of the face each side, its width and
	   depth, ledges, steps and bays varying along it, beginning and ending
	   on the one joint section every chunk has, so any meets any;

	3. its features: bridges, pipes, buttresses, overhangs, and at every
	   12th a spoke's foot;

	4. its mount areas: flat lengths of wall, ledge tops, the floor, the
	   undersides of bridges, the top edges, each a frame and a size;

	5. its meshes at each level, and the shapes of what can be hit.

  Then what is mounted: from its mount areas, by the seed and the
  difficulty, its add-ons, each a kind and a frame. They come and go with
  the chunk.

* Bridges, braces, legs, the spokes' lattices and the like are members, of
  one generator in common: box sections and cylinders, each a line, a size
  and its panels, its faces made of metal panels, quads of sizes of their
  own, each its number and where on it, for the plates and the hash of
  their variety. The one list of members is the mesh and is the fields the
  bake of light marches rays on, so a shadow is always of what is drawn.

* The structure is fixed: bridges, ledges, spokes. What is mounted on it
  can be destroyed: turrets, wall guns, the emitters of barrier gates,
  power nodes, masts, catwalks, whose pieces tumble away down the trench
  and never block it.

* The trench is 37.5 m wide and 35 m deep.

## Loading and levels of detail

* The chunks are a tree along the path, as Drive's land is a tree over its
  ground: 128 m the finest, six levels, to 4 km, a chunk drawn as its two
  finer ones once its nearest end is within 1.7 times its size of the eye.
  The six 4 km chunks are the whole ring; those within a quarter of the
  ring of the eye are drawn.

* A fine chunk's mesh carries at each corner the nearest place of the next
  coarser and its normal, `lib/mesh/morph.inc`, and is brought to it by the
  vertex shader as it nears the distance it is changed at: the kit of the
  walls sinks into them. A chunk's ends are the joint section at every
  level, so neighbours of two levels meet with no crack.

* Each kind of add-on has its levels made once; the craft and the fighters
  theirs from their fields; a spoke's shaft is coarse, its foot a chunk.

* The farm makes the nearest first, coarse before fine; the coarse levels of
  the whole ring are made in the dive.

## Shaders

* Vertex: a mesh's parts each with its own matrix, a turret one draw, its
  head turned, its barrels raised and kicked; the morph; the fade at a
  quarter of the ring; flames and the fields of gates rippled by noise.

* Particles: the library's, `lib/gpu/particles.inc`, Space's grains made
  of it too, all of a kind one draw, the GPU moving each piece from where
  and when it was thrown, the CPU only adding them. Kinds: Space's grains; sparks, hot streaks drawn
  added; shards, spinning lit triangles of shiny metal that catch the sun,
  the sky and the lights as they turn.

* Light: the sun's on the fixed structure baked into each chunk when it is
  made, soft and out to the horizon, a spoke's shadow across the ring with
  it, by a kernel marching rays on the structure as fields; so too each
  point's sight of its nearest two warning beacons, amber, turning, so a
  beam sweeps round and the shadows of braces and catwalks swing across the
  trench with it at almost no cost a frame. The time saved is spent on what
  moves: the craft's shadow map and a fine one round the player's, as
  Drive's cars have; the nearest great flash's shadows for its short life;
  the nearest beacon's of the craft; and many lights with no shadow, every
  bolt, the engines, the sparks.

* Switches: a shader for each kind of mesh; a choice for each pixel made of
  data, layers and masks; the ladder of detail by inputs, as Drive's. A
  shader built twice by a constant only if the Pi measures that it needs
  it.

* Textures: plates baked by shaders of our own into texture arrays with
  their mips, as Space's sky is baked: heavy, ribbed, vented, hatched,
  grating, each colour, a mask of polish, wear and glow, and a normal map of
  bevels, seams and ribs; a finer one of rivets, scratches and pitting,
  brought in only near. Over them, cheaply: each panel's tile turned or
  flipped and its tint and wear by a hash of its number, patches, grime at
  a large scale from a second lookup, streaks back from vents, heat colour
  round the guns, each sector's own scheme between spokes.

* Reflection, as Space's buoys: polished metal shows the sky and the sun; the
  beacons, bolts and flashes glint in it; the floor brushed along the
  trench, so a light is drawn out into a long streak; and the station
  itself in it, the reflected ray tried against the ring and the spokes, so
  the floor mirrors the arch overhead and the spokes rising.

## Sound

* The engines: a recording played at the pitch of the speed, a surge as it
  quickens and a sigh as it slows, echoing in the trench as Drive's tunnels
  do, muffled in the cockpit. Each gun its own shot, its pitch moved a
  little shot to shot; bolts placed and passing; hits, blasts, metal.

* Music: the toolbar's prev, play and next, the user's Jukebox favourites
  behind it, `apps/media/jukebox/music.inc`, as Space plays them.

## Stages

1. The ring, the path and the trench's chunks, loaded by the tree, drawn
   with baked plates; the sky; both views; the autopilot flying it.

2. Spokes and the station's face.

3. Add-ons: turrets and wall guns, beacons, the bake of light.

4. Bolts, particles, hits, wrecks; sounds.

5. Fighters, big ships, rocks; the port; our orbital fire.
