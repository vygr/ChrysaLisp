# Space

`Space`, in the demos, is a flight through a field of rocks in deep space,
drawn by the GPU through shaders written in ChrysaLisp's own shader language,
on the framework of Flight. Behind it all is the Pillars of Creation, as the
Hubble Space Telescope saw them, and it plays the user's Jukebox favourites
behind it.

## What is in it

* The sky: the Pillars of Creation in one direction, laid on the sky as a
  window of it is seen through, their nebula carried out past the picture's
  edges into the dark so it has no frame; the galaxy's band round all of it
  and a nebula of their colours on the far side; the stars, with Hubble's
  spikes on the bright ones; and the sun, a disc and the glow round it. All
  of it fixed in the sky as the eye turns.

* The rocks: 450 of them of eight shapes, each a field made into a mesh by a
  farm of children, lumps and ridges of noise, flat faces broken off,
  craters bitten out and six small chunks cracked out of the surface, each
  a flat broken face with a step round it. Each is made at three levels
  of detail, some 17,000 triangles close to, 4,000 further off and 1,000
  far off, where it is fogged into the sky, the coarse ones made first;
  each level morphs to the next as the rock goes further off, at 8 and
  24 times its size, so none pops, `lib/mesh/morph.inc`. The finest is
  the GPU's only. The chips are of the mesh, so a small rock's are small.
  What makes them rough closer still is their shader: the moon's surface
  on them from three ways, finer as they come close, and a bump of a
  grain the size of the rock's own, there close to and fading out further
  off. Matt, lit by the two lights of the sky,
  the sun and the Pillars' nebula a quarter as bright and of its colour,
  and fading into the dark far off.

* The field: the rocks in clusters, each begun a big one with smaller ones
  orbiting it, all drifting and tumbling, pulled to one another by their
  weight. A cluster is its rocks, none of them special: its middle is the
  middle of their mass, going as their mass goes, and any rock of it breaks
  as any other. Two clusters whose middles come together, the heaps run
  into one another, are made one, never by how far a heap reaches, and
  one left empty, merged or nuked away, is by chance sent out again out of
  sight, rocks borrowed from out of sight round a new middle, one of them
  made big, so the field never runs down when left alone. Where
  two meet they crunch, not bounce: little comes back, the smaller is thrown
  the more, their faces grip as they grind past and spin each other, and
  grains of rock spray from the place they hit. A crunch is heard by how
  far off it is and from the side it is. Each rock meets as its own shape,
  a box or a ball, turned as it tumbles.
  The ship that hits a rock is stopped and shoved out of it with a clunk,
  as loud as it was closing on the rock and from its side, heard as a rock
  comes to touch it, never as one goes.
  The buoys are as heavy as a big rock, so a rock that meets one is
  bounced off it and the buoy hardly moved from its cluster, and the ship
  clunks on them. Each has a gravity of its own, pulling the rocks round
  it as a big rock does, as hard as one 35 across whatever the buoy's
  size, so its cluster heaps up. A buoy takes a missile that hits it
  without a blast, jostled along the missile's way with sparks and a
  clunk, never broken, its lamp rocked over; it keeps its station again
  in time. The dust of space slows a rock going faster than 12, a rock a
  blast throws coming down to it in a few seconds, so it may be caught in
  a heap again; slower drift and orbits it leaves as they are.

* The buoys: markers in the field, most keeping station beside a cluster
  and a few in the open between. A buoy reads the rocks round it and
  flashes green, yellow or red, and the faster the greater the hazard, red
  when a rock passes close; one in the open is ice blue when calm; its flash lights the rocks round it in its
  colour; and its glow round its lamp. Polished metal that mirrors the sky
  round it as it is drawn, the nebula, the Pillars and the stars, and the
  sun. A buoy turns, slowly, when it must, to keep its lamp in the half
  of space round it the ship is in, so it is seen, each pointing its own
  way; one knocked out of it turns back as its rocking dies. A buoy keeps
  station by the middle of its cluster's mass. A cluster in sight with no
  buoy has one flown in to it from out of sight, if it has rocks enough to
  hold a buoy's interest, three at least; a buoy whose cluster falls below
  that loses interest and flies off to another, seen to go. Buoys never
  seek out a cluster with one, but two clusters made one keep the buoys of
  both, up to three, so they fall in together and go off together; more
  would only knock the rocks about between them.

* The field keeps itself in hand: a buoy whose cluster is too hazardous look
  after look, its mass, as big as one rock of all of it, by the root of its
  count of rocks, 490 or more, and it or its cluster's middle in view, arms,
  sounds a klaxon, flashes white fast for three seconds as it dives into its
  cluster's middle, and goes nuclear there with a boom, if its cluster is
  hazardous still and in view as its fuse ends, else it stands down; a buoy of
  no cluster never goes. A heap shot to pieces keeps its mass and is the more
  hazardous for its count, so missiles bring a nuke on, and one nuked, its mass
  shattered away, the less. A cluster is kept the heap round its middle: a rock
  flung or drifted far from it leaves it, and a loose rock come near joins it.
  Each cluster keeps an account of itself, its middle, its going, its reach, its
  mass and its hazard, and its buoy, the auto pilot and the field read it, never
  working it out for themselves. A nuke strikes as a missile does, with more
  force: a missile hits the one rock it meets once, a nuke each rock near it,
  the more times the nearer, twelve at its middle. A rock breaks into pieces of
  the next size down when it has taken a hit for each 12 of its size, the hits
  it had over carried into its pieces, so near a nuke a rock is broken down and
  down; one whose pieces would be too small is shattered, grains thrown out, and
  sent off out of sight. Its blast, far bigger than a missile's, throws the
  pieces out of the heap, and the hits it left on the rocks it did not break
  stay with them. So a heap that would slow the frames is worn down and pushed
  apart, and a buoy going off again at what is left wears it down further, till
  there is nothing left to set one off.

* The ship: a short sharp ping of white light every second or so, that
  lights the rocks close to.

* Missiles, to shepherd the rocks: a click fires one through where it is
  clicked, a missile with a hot nozzle and a trail, that goes off at a rock
  or at the end of its fuse. Its blast goes out as a front of pressure,
  throwing each rock it passes out from it, as hard as the pressure on its
  face, a small rock far and a big one little, and tumbling end over end
  away from it; the rock it strikes spun by where it is struck, hard off
  its middle and not at all through it, hit on hit spinning it up, a big
  rock the slower, as it is the heavier. A rock struck straight on enough
  times for its size breaks into two or three of the next size down, the
  pieces half in each other as they start and parting slowly, a spray of
  grains between them; the smallest shatter at the first hit. The pieces
  are rocks borrowed from out of sight, and the rock broken is sent off out
  of sight and made again a size of the range it began in, a cluster's big
  rock big, so the field keeps its count, its sizes and its mass, and its
  frames. The blast flashes, lights the rocks round it before any
  buoy's light, throws out grains and is heard.

* The ship goes by thrust: thrust pushes it on, and drag slows it to a stop
  without, so it can stand and look. A rock blocks it, and it slides off.

* Two ways of flying. Auto pilot is a tour guide: of the headings round the
  way it wants that are safe it takes the one through the tightest gap,
  and it makes runs through the clusters of the most rocks near, one after
  another, wherever they are, not coming back to one it has been to for a
  while. It goes fast between
  them and slow in a swarm, to weave through it, and on past it before it
  chooses the next. It burns as it needs, turns before it goes, and bumped
  head on, turns away and goes for another.
  Mouse is steered by the pointer, straight where it points.

## Using it

* The toolbar: the first button, or Esc, holds the flight and lets it go, all of
  it still, a blast half gone off too. A second on it stops drawing, till its
  size is changed or it is let go; Auto pilot
  and Mouse; the song before, play or pause and the
  song after, of the user's Jukebox favourites, the ones it has kept.

* The window's max and min buttons: a size up or down of three, 640 by
  480, 1024 by 768 and 1280 by 960, the one it was left at kept; one
  the screen has no room for made smaller, its shape kept, and fitted
  again as the GUI is resized, `(view-room)`.

* In Mouse mode the pointer is the stick: left and right of the middle to
  turn, above and below to climb and dive, gently near the middle and hard
  at the edge, off the picture to fly straight.

* A click on the picture fires a missile through where it is clicked, in
  either way of flying; three may be out at once.

* The right button held over the picture is thrust, in either way of
  flying: the ship speeds up, a roar rising with it, and when it is let go
  drag slows it, the roar dying away.

The way of flying, the size, the music and the detail are kept in the user's
`space.tre`.

## Detail

Each rock drawn is work for the app as well as the GPU, so less detail
draws the rocks less far, their fade into the dark coming in with them, and
the bump goes when the frames are no longer smoothed. A big rock is drawn the further, as it is
the more of the frame, and one 40 across or more all the way, so a big rock
in front never fades:

0. All of it.

1. The rocks drawn to 90% of the way.

2. The rocks drawn to 80% of the way.

3. The rocks drawn to 70% of the way.

4. The rocks drawn to 55% of the way.

The GPU has levels of its own, of how smooth the frame is, the mean of so
many sub-frames, lib/gpu/sub_frames.inc, and only the side that holds the
frames back moves:

0. Four sub-frames.

1. Three.

2. Two.

3. One.

4. No bump.

Space starts at the least the first time. Each second how far its rate is
over or under 52 frames a second, the middle of 45 to 60, is added up, and
a level down is taken when that is far enough under, a level up when far
enough over, lib/gpu/detail.inc. It keeps the level it was at. A change of level eases the distance over a second or two,
so rocks go into the dark sooner, not at once. The status line says the
rate, how frames are drawn, the detail if it is less than all of it, and
how many sub-frames, AA 4 to AA off, when the GPU draws them.

A frame waits three times as long as the app took over the last one, at
least, so the app has a third of its node and what is beside it the rest.

## How it is made

`apps/demos/space/`:

* `app.lisp`: one Space on the system, else none; `app_impl.lisp`: the window, the flight, the sounds and the frame.

* `field.inc`: the rocks and buoys and how they move, meet and are heard,
  and the way through them; no GUI, so it is tested on its own,
  `tests/apps/demos/space/field.lisp`.

* `rock.inc` and `child.lisp`: the fields of the rocks and the buoy, and the
  child of a `Jobs` farm that makes each a mesh, kept, `lib/files/cache.inc`,
  a rock by its seed and level, the buoy, the missile and the visitor's
  parts by what they are, with the files whose code makes them, so each
  is made the once, Space keeping 256 MB under `cache/space/`.

* The shaders: `rock_`, a `_vertex` and a `_lit`; `buoy_lit` with
  `rock_vertex`; and `glow_`, the light round a buoy's lamp. A grain is a
  puff of the library's, `lib/gpu/shaders/puff_lit.shader`, lit by
  `(grain-vals)`, rock coloured in the sun's and the Pillars' light, each
  its own shade, held then fading, Trench's rocks' grains too.

* The grains are the library's particles, `lib/gpu/particles.inc`: each a
  speck, an instance, all of them the one draw, the GPU moving each from
  where and when it was thrown, where it is nearest the eye as the field
  wraps; a spray 64, at most 128 sprays' worth, the oldest let go of.

* The sky is the library's, the sky of deep space Space and Trench share:
  `lib/gpu/space_sky.inc`, where the sun and the Pillars are in it and their
  light; the shaders `space_sky`, with `sky_vertex`, and `space_sky_map`,
  the sky a way, imported by the sky, a buoy and a visitor alike, one map of
  all of the sky, the nebula, the Pillars and the stars, read where the way
  meets it; and its pictures, `lib/gpu/data/`, and how each is made, its
  `README.md`, each but the Pillars made by a bake of its own: the nebula by
  `bake_space_nebula.lisp`, and the sky's one map of it and the stars by
  `bake_space_sky.lisp`, the shader `space_sky_bake` drawn over it, the
  stars drawn by `space_stars.inc` and kept only there.

* The sounds are recordings of the tree's `media/sounds/`, credited there: the
  crunches of `media/sounds/impacts/`, the clunk its `thud.wav`, the boom and
  the blast of `media/sounds/explosions/`, the thrust and the launch of
  `media/sounds/engines/`, the klaxon of `media/sounds/alarms/`. A crunch is
  played as loud as its hit is heard. The roar of thrust is held while the ship
  thrusts, `(sfx-hold)`, from a place in its loop at random each time, and let
  go of to die away.

The rocks and buoys are things of a `Physics` world of `lib/physics`,
`docs/lisp/physics.md`, 1000 round every way, in cells of 62.5, and all
the field's looks are asked of it:

* A rock is a thing of kind `:rock`, sharing the field's own doubles of
  its place, drift, spin and shove, as heavy as its size cubed, tumbling.
  Its shape is a ball as far as it reaches till its mesh comes, then the
  bound the child that made the mesh baked of it, `lib/physics/bake.inc`,
  the mesh put about the bound's middle. A rock resized is resized in
  place, `(:scale)`.

* The world meets the rocks in twelve parts, a part a frame. Two rocks
  that touch are the handler of `:rock` and `:rock`, which crunches them
  by the Mover's hit; a pair is met once in twelve frames, so a shove out
  is eased in over the frames till it meets again, and a small rock
  resting on a big one does not judder.

* A big rock's pull is a sense of kind `:pull` round it, looking once in
  three rounds, as a pull changes slowly. The pairs of `:pull` and
  `:rock` are gathered, and all of a frame's pulled in one call, `(.
  mover :attract)`.

* A buoy is a thing of kind `:buoy`, as heavy as a big rock, with a pull
  of its own. It meets nothing till its mesh comes, then it is its baked
  shape hung from its lamp, turned as the buoy is, `(:follow)`. A rock
  and a buoy have no handler: the world bounces them itself.

* What is at a place, in a nuke's core and round a buoy is `(:near)`,
  and the rocks the frame may see are `(:view)`, so no rock is scanned for
  any of them.

* The ship is a thing of the field's world as the rocks and buoys are, a
  ball, of `:every 1`, so it is met every step where they are met a part
  a step: the world's sweep tells its handler of each rock and buoy it
  touches, and the frame hits it off them, the Mover's hit.

* The visitor is a thing of the field's world too, of no shape of its
  own: each part of it whose mesh has come is a part of the thing,
  `(:part)`, placed each frame where the craft's own matrices have it,
  `(:part_at)`, and the sweep tells its handler of each rock and buoy a
  part touches. The handler asks which part, `(:met)`, and the hit is
  given how far that part is from the craft's middle, so a knock on a
  ring sets it wobbling. A ball round it till its parts' meshes come.

* The ship's clunk is the `Touches` of `lib/physics/touch.inc`.

The rocks' pixel shader has one list of inputs for all of them, so it is
packed the once a frame; what is a rock's own goes in its vertex shader's,
and on to the pixel shader.

A frame is a list of draws given to a `(Render-tris)`,
`lib/gpu/render_farm.inc`, see `docs/ai_digest/render_farm.md`: the rocks
and buoys the eye sees, the sky after what hides it, and last what adds
light, the buoys' glows and the grains. A rock is drawn where it is nearest
the eye of all the places it is, the field going on every way. The auto
pilot looks at seven headings a frame, so its looking holds no frame up.

`+frame_log` in `app_impl.lisp` logs each second its rate, its detail, the time a
frame of each part of the app's work and the GPU's, the rocks drawn, the time
its nukes took and the time it paces by, for tuning.

`+bench` in `app_impl.lisp` is a benchmark: the field is made in the view ahead,
every cluster's middle and every loose rock somewhere in it, the ship still,
the detail held, the music off and nothing saved, the frame log kept, and the
app gone after `+bench_secs`. All the field is seen for the first seconds,
till its heaps go nuclear, so a run of it times the worst a frame meets, the
same each time, to measure a change by. Run on a hidden desktop, runs one
after another a few seconds apart.

The app takes no more than a third of its node: the next frame is three times
the work of a frame on, eased over ten frames, so a frame heavy with a nuke
does not hold back the ones after it.
