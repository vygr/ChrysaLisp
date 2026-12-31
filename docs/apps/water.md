# Water

`Water`, in the demos, is a dive through a reef that goes on every way,
drawn by the GPU through shaders written in ChrysaLisp's own shader
language, on the framework of Flight and Space. The diver rides a scooter,
always under the water, and the user's Jukebox favourites play behind it.

## What is in it

* The reef: the seabed, outcrops of rock on it, shallows that break the
  surface, and caves under it, all one field. Marching cubes make it a
  chunk at a time as the diver goes, each chunk the same every time it is
  made, so the world has no end and is the same each visit.

* The caves: tunnels between the junctions of a lattice, shafts down from
  the seabed, chambers with stalactites and stalagmites, their mouths worn
  round where they open out of the rock. Every cave joins the rest.

* The light: the sun comes down through the water, caustics on what faces
  up, the reef's shadows, Snell's window overhead and the surface a mirror
  outside it. The water hides all with distance, less so up and down. In
  the caves there is only the diver's lamp and the light through openings.

* The seabed is strewn with stones and grows weed, placed by a hash of the
  place, so the same every time: slabs of layered sandstone, broken pieces
  of it lying with the slope, basalt boulders and clusters of hexagonal
  columns, in regions of each; kelp and sea grass in patches, swaying in
  the swell. They come out of the murk as the diver nears, so none is seen
  to appear.

* The fish: schools of silver fish and of striped reef fish that keep
  together, wander, turn from the rock and the stones, and scatter from
  the diver, from further off the louder the scooter. Schools of a kind
  that meet join, and stay one till the diver or a shark scares them
  apart, when each group big enough is a school of its own. Now and then a
  shark, curious of the diver, which they scatter from too, and a ray
  gliding over the seabed, its wings flapping. The shark and the ray are
  solid, the diver bumps off them; the schools it swims through. They come
  in ahead where the water hides them and are let go of behind.

* The sound: the scooter's whine rising and falling as it is used, a thud
  as the diver hits the rock, a stone, the shark or the ray, as loud as it
  was hard, and the
  sonar, a ping every few seconds and its echoes off the stones in view,
  each the later and fainter the further its stone and the more to the
  side, the louder the bigger it is, from its side, in stereo; none out of view, and the seabed, the
  caves and the weed make none.

* Two ways of swimming. The auto pilot is a tour: along the middle of the
  tunnels, down shafts to the caves and always out again, along the side
  of formations and skimming the seabed, about a quarter of its time in
  the caves. It takes over from the pointer on the way it was going.
  Mouse is steered by the pointer.

## Using it

* The toolbar: the first button, or Esc, holds the swim and lets it go, the eye,
  the fish and the clock still while it is held. A second on it stops
  drawing, till its size is changed, more of the reef comes or it is let
  go; Auto pilot and Mouse; the song before, play or pause and the song
  after, of the user's Jukebox favourites. Where the eye is, the way it
  faces and whether it is held are kept in its config, to say where a run
  was left; each run starts swimming at a place of its own.

* The window's max and min buttons: a size up or down of three, 640 by
  480, 1024 by 768 and 1280 by 960, the one it was left at kept; one
  the screen has no room for made smaller, its shape kept, and fitted
  again as the GUI is resized, `(view-room)`.

* In Mouse mode the pointer is the stick: left and right of the middle to
  turn, above and below to climb and dive, off the picture to swim
  straight.

* The right button held over the picture is the scooter at full, in
  either way of swimming, eased up to three times the speed and back as
  it is let go.

The way of swimming, the size, the music and the detail are kept in the
user's `water.tre`.

## Detail

Water draws as much as the GPU keeps up with: each second how far its rate
is over or under 52 frames a second, the middle of 45 to 60, is added up,
and a level down is taken when that is far enough under, a level up when
far enough over, lib/gpu/detail.inc. It keeps the level it was at. Less detail sees less far, the murk coming in with it, and
makes its chunks of fewer cubes:

0. All of it, to 90.

1. To 80.

2. To 70, chunks a little coarser.

3. To 60, coarser.

4. To 50, coarsest.

All of a chunk's neighbours are made of as many cubes as it is, so they
meet with no gap. The GPU has levels of its own, of how smooth the frame
is, the mean of four sub-frames, three, two or one, lib/gpu/sub_frames.inc,
and only the side that holds the frames back moves. The status line says
the rate, how frames are drawn, the detail if it is less than all of it,
and how many sub-frames, AA 4 to AA off, when the GPU draws them.

## How it is made

`apps/demos/water/`:

* `app.lisp`: one Water on the system, else none; `app_impl.lisp`: the window, the dive, the chunks wanted and let go of, the
  sounds and the frame.

* `field.shader`: the reef, how much water there is at each place, called
  from Lisp too, `(shader-vp-func)`, so the diver and the auto pilot know
  where the rock is. It is three files: `reef_cells.shader`, the reef's
  numbers and what is of a cell of its caves and nothing else, its
  junction, its tunnels and their bends, its chamber; `reef_hash.shader`,
  what the caves ask of a cell, worked out of its hash as it is asked;
  and `reef_body.shader`, the field. A kernel run over a chunk's grid has
  the middle one from `reef_table.shader` in its place: the same numbers
  read from a table of the cells near the chunk, which `chunk.inc` makes
  the once a chunk, where every place of the grid worked out the same
  nine junctions again, most of the field's time. The field by the table
  is the field by the hash to the bit, `tests/apps/demos/water_reef.lisp`.

* `chunk.inc` and `child.lisp`: a chunk, the job a child of a `Jobs` farm
  does to make one, kept in `cache/water/` by its place, `lib/files/cache.inc`,
  so it is made the once; a run starts the diver within 2 cells of a home
  cell, so among the chunks of the runs before. `grid.shader` works out its field, `cases.shader`
  which cubes the surface goes through, and only those are marched, by
  the tables of `lib/mesh/surface.inc`. A chunk is marched a cube past each
  face, so it covers the seam with its neighbours.

* `stones.inc` and `weeds.inc`: the shapes of the stones and weed, a few
  of each kind made once at three levels of detail; `chunk.inc` says where
  they lie. A stone is a field written as a shader, `sandstone.shader`,
  `columns.shader` and the library's `lib/mesh/rock.shader`, run over its
  grid and marched by `lib/mesh/field.inc`; `stones.inc` makes its numbers
  of its picks. The sandstone and the boulder are each the one closed
  piece of any picks, their fields how far they go along each way out
  from the middle, the sandstone bed by bed, its top eaten down in steps
  toward its edge, and each kept to its biggest island,
  `(mesh-mainland)`; the columns are pieces apart, as they are meant. A
  stone's levels are 44, 22 and 11 samples across, the columns twice
  that, each morphing to the next as it goes further off, at 20 and 45
  times its size, so none pops, `lib/mesh/morph.inc`.

* `fish.inc`: the fish, their meshes and how the schools move.

* `route.inc`: the job a child does for the auto pilot, the line down the
  middle of a tunnel from one junction to the next, or over the reef.

* The shaders: `reef_`, `stone_`, `weed_` and `fish_`, each a `_vertex` and
  a `_lit`; `water_lit`, the water round and over; `light` and `look`,
  shared, the light at a place and how the water hides it.

* The sounds are recordings of the tree's `media/sounds/`, credited there: the
  sonar's ping and echo of `media/sounds/sonar/`, the scooter's whine
  `media/sounds/engines/prop.wav`, the thud `media/sounds/impacts/thud.wav`.
  Each echo is a sound of its own, sent as the ping is and begun as late as its
  stone is far, `docs/lisp/audio.md`.

The chunks are asked of the farm nearest first, no more out than it has
children, and none twice. One let go of behind is kept, up to a cap of
bytes, the furthest from the diver let go of for good first, so one wanted
again is put back with no work.

What moves and what it meets is a `Physics` world of `lib/physics`,
`docs/lisp/physics.md`, one that roams, its things never brought back
into its box:

* The sub is a thing of no shape, that only moves. Its thrust is its own
  `:flow`, the speed it would go, which its drag takes it to, eased up as
  the scooter is held and down after, and it turns its going to the way
  it faces, `:align`.

* Each fish is a small ball of its kind's mask, the shark and the ray a
  box about the body, of its length, `(fish-box)`, turned as it swims by a
  quaternion it follows, `:follow`, set in place each frame, `(fish-turn)`.
  Each has a sense round it
  kept, `(:keep)`, of the fish of its kind it sees, of any school. Its
  velocity is set each frame from `(:flock)` of them, and the schools
  join and split by what those senses hold.

* The stones are a static world: each chunk's are fixed things of its
  group, `(:fix)`, of their kind's shape baked by the child that made the
  mesh, put in as the chunk comes and let go of with it, `(:unfix)`.

* The sub is a thing of the world, a ball as far clear of the stones as it
  keeps, of a mask of the stones, the shark and the ray: the world's sweep
  tells its handlers of each it touches, and it is moved out of them, so
  it bumps off them and swims through the schools; a fish school steers
  round those near it, and the sonar hears the nearest of those in view
  by `(:view)`, of the frame's own sides, and `(:ways)`. The rock itself is the
  field, asked of directly.

* The thud is the `Touches` of `lib/physics/touch.inc`, the rock given the
  way it faces, so a slide along the sand into a wall is heard.

The auto pilot is a Nav, `docs/lisp/nav.md`, following its line,
`nav-aim-follow`, and turned by `nav-turn-to`; the pointer turns it by
`nav-turn-pointer`.

A frame is a list of draws given to a `(Render-tris)`,
`lib/gpu/render_farm.inc`, see `docs/ai_digest/render_farm.md`: the chunks
the eye sees with their stones and weed, the fish, and last the water
round and over, behind all of it, after what hides it.

`+frame_log` in `app_impl.lisp` logs each second its rate, its detail and the
time a frame of each part of its work and the GPU's, for tuning.
