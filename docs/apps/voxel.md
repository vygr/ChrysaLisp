# Voxel

A 3D Spectrum. `Voxel`, in the demos, is a flight through a cube of space of
1024 voxels each way, a volumetric display with the ZX Spectrum's idea of
colour: a bit a voxel says if it is there, another if it is the ink or the
paper of its cell, and the attributes are the cell's, 8 by 8 by 8 voxels. No
triangle is drawn of any of it. A ray for each pixel goes through the bits
themselves, in shaders written in ChrysaLisp's own shader language.

This is in six parts: what there is to see and how to fly it, what the space
is made of, how a ray goes through it and is lit, how to add a world, a
material or a lamp of your own, the things that move, and what it costs.

## What is in it

* The cube goes round, each way that its world does: what flies out by one
  face comes in by the one opposite, and so does what is seen. The city,
  the halls, the chapel and the garden have a top and a bottom, and the station has space on every
  side. The haze is thin for most of the way, and thick by the distance at
  which the same thing would be seen twice. The widest lenses do see one
  twice.

* Any world can be cut out of itself, a solid cube hung in its own sky, and looked
  at from outside. See "From Outside".

* Ten worlds, each carved on the GPU as it is asked for, from a field, solid
  where that is below 0. They are under "The Worlds".

* Ink and paper: a cell has two colours, and a colour that is none is seen
  through, by the eye, the shadows and whoever flies.

* What a colour is of: how much it mirrors, how sharp a light is in it and
  how much it glows, 0 to 15 of the first two. Chrome, copper, gold, lacquer,
  jade, glass and water are rows of the one table. A mirror is seen in a
  mirror, three deep.

* How it is finished: clear glass, that the eye goes on through with what is
  behind it tinted and a little of what is before it mirrored; panels, as of
  a hull; veins, as of polished stone; bricks, slabs of concrete, a road's stones
  and a tower's cladding. Each is a sheet made once and laid on, so a new
  marble or brick is a row of the table. And one is of when and not of how:
  what glows by night alone.

* Smooth or square: a bit of a cell says its voxels are of a surface that is
  smooth. How far off the surface is is kept at each second voxel, and the ray
  meets that surface, not the voxel's face. What is of cut stone keeps the
  plane of a face to each block of 4 by 4 by 4 instead.

* Two sizes of voxel: a cell may be split into eight, each of 8 by 8 by 8
  voxels half as big and with an ink and a paper of its own. It is for what is
  thin or close to, as a rail and its posts, and only there.

* Things that move: a click throws a steel ball where the pointer is, and three
  of the worlds have a machine, a castle and a clock for it to go at. See "Things
  That Move".

* Light: the sun by day and the moon by night, with their shadows, corners
  and hollows that are darker, and lamps in the worlds, balls, square lanterns
  and flat panels, room for 512 of them, each with shadows of its own and the
  air aglow about it.

* The craft's own lamp, a beam ahead, brighter as the night comes on.

## The Worlds

1. **Isles**: islands that hang in the air, grass over earth over rock, with
   striped hoops between them and a gold ball in each hoop.

2. **Clock**: a clock as high as a house in a cabinet of walnut and glass, on an
   island of its own. Its wheels are in each other's teeth and go round as its
   pendulum lets them, and its hands are at the time it is. Two more wheels lie on
   the floor, with wooden soldiers that ride round on the bigger. A pane
   that is hit breaks into shards, and those into bits as they land, and after a
   while it is whole again.

3. **City**: towers of near 50 floors, the taller ones stepping in as they
   rise, of brick, concrete and cladding, with glazed bridges between them,
   pools and masts on their roofs, and tarmac streets with painted lines and a
   lantern at each corner. As it gets dark its windows and its street lamps
   come on, a few floors and then a few more.

4. **Castle**: a castle in a round moat, with a hall whose windows are of
   stained glass. Its walls, the teeth of its towers, a tower in the yard and the
   panes of the hall are loose, so they can be knocked down, and each stands
   itself up again a while after it has stopped falling.

5. **Shapes**: balls, rings, cubes, cubes with a ball cut out of them, and
   ones that melt together, a test of mirrors, metals, chequers and slats.

6. **Halls**: three storeys of pillars and vaults by candlelight, each storey
   of its own marbles, with round wells that go down to a pool, and domes and
   towers on the roof.

7. **Station**: a space station with the Earth in its windows. Two square
   rings, one under the other, are joined at each corner by a tower that has a
   lookout, a mast and two wings. Four spokes go in from the upper ring to a
   garden round a pool, its trees in leaf and in blossom, under a dome of
   glass. Four more go in from the lower to a hall of plants. A well, with a
   line of light down each side, goes through both to a hangar that hangs under
   them, open to space, with shuttles on their pads, and the engines are under
   that.

8. **Chapel**: a stone chapel on a lawn, a nave of six bays with an aisle to
   each side, two towers with spires, and flying buttresses down each side. All
   its windows are of stained glass, so where the sun comes through them it
   lies in their colours on the pillars, the pews and the walls. In the
   morning it is the rose window's, down the length of the nave, and after
   noon the aisle windows'. By night its lamps are lit, and the glass is
   seen from the lawn.

9. **Marbles**: a machine of marbles in a hall with a floor of chequers and a
   gallery round it. Balls roll down four half pipes to a wheel that lifts them back to the
   top. One starts a curl of dominoes, dots and all, that stand
   themselves up again once they are down, as does a wall of blocks.

10. **Garden**: what a voxel can be, on plinths that grow out of the floor, and
   no end to it. A gold knot hangs over a pool with ripples on it, and
   round that are a ball made four ways, smooth, in cut faces, in voxels and in
   whole cells; a ball of the one sheet, copper on the one side and jade on the
   other, that never meets itself; drops of chrome run together; a twisted
   post; balls in balls with a light in the middle; a band with only the one
   side; a sponge, holes in holes, with a bite out of it; and a knot in a bubble. Ropes of
   stone go up out of the hills and over the ways to the next garden.

The isles and the shapes go round every way. Leaves and
grass are left as voxels with their edges, and what is built is flat and crisp
or smooth and round.

## Using it

* The toolbar: the world, by its key, so 1 to 9 and then 0; hold it still or go on; how it is drawn,
  all of it, no shadows, no occlusion, plain, or how many steps each ray
  took; who flies it, itself or you; the craft's lamp; the world from outside;
  and the song before, play or pause and the song after, of the user's Jukebox
  favourites.

* The slider under it: the time of day.

* `1` to `9` are the worlds, `0` is the garden, `O` goes outside and back in, `L` is the lamp,
  `Esc` holds it still, `-` and `=` are slower and faster, and the wheel is the
  lens, nearer or further.

* The pointer turns it, the more the further from the middle, W and S thrust
  it on and back, A and D to the sides, E and Q up and down, and the left and
  right arrows roll it. Any of the keys that fly it takes it over from
  itself. It slides along what it meets.

* The left button throws a steel ball to where the pointer is, a press a ball. At a
  world cut out and looked at from outside it is thrown in by the side that is met.

* The window's max and min buttons: a size up or down of three, 640 by 480,
  1024 by 768 and 1280 by 960.

* By itself it flies on while the way is open, and turns to where it is open
  furthest when it is not.

Where it was, the way it faced, the world, the lens, the lamp, the time of
day, whether it was outside and the rest are kept in the user's `voxel.tre`.

The first time a machine has it, or after a change to its shaders, the GPU's
driver has to build what carves the worlds. The title says how many are to go,
a quarter of a minute of it on an M4 Max, and no more than a few seconds from
then on. The world you are in flies on while another is made.

## From Outside

`O` cuts the world out of itself: a cube of 1024 voxels each way, first seen
from the side its light is on. It keeps the sky it has: the halls, the city and
the others of the air hang in that, by day and by night, and the station in
space, with the stars and the planet.
By itself the craft goes round it. Any key that flies takes it over, and then
it can go in by one face, through the world, and out by another. `O` again puts
the world back, and the craft in it.

A world is cut clean where the cube ends. A hill that goes on past the wall is
seen in section, in the colours it has inside, so the
halls are a doll's house, all their storeys at once.

A world that ends may be left without `O`, by the walls it ends at: the station
by any of them, to look back at it, as may the clock, the castle and the marbles, and the city, the halls, the chapel and the garden by the top. In
space the eye may go two cubes out, and as far from any world cut out, but over
one in the air that is not, a quarter of one.
Left to itself out there, the craft heads back in.

```image
docs/diagrams/voxel_outside.cwb
```

It is little more to do. A ray that starts outside is first taken to the wall
it comes in by, and one that misses the cube is the sky at once. From there it
is the same ray as ever. The other rays, to the sun and to the lamps, and the
one on from a mirror, stop at the walls, as there is nothing past them. A lamp
that is only near by way of the far side does not light what is here, nor does
a voxel there darken a corner, and the smooth surface of the last block by a
wall goes on past it as it is.

## What the space is made of

The cube is not one grid but a grid in a grid in a grid, and each has its own
to say of the world, at the size that is right for it. Light changes from
room to room, so a room of 128 voxels has it. A material goes over a wall and
not a speck, so a cell of 8 has that. Which way a surface faces is a thing of
its shape close by, so a block of 4 has that where it is cut, and where it is
smooth how far off it is has a place to each second voxel. All that is left for a voxel is
its matter: is it there, and which of its cell's two is it. That is what a
Spectrum did with its screen, a bit a pixel and the colour by the 8 by 8, and
here there are three more sizes of it, and one more way to go.

```image
docs/diagrams/voxel_levels.cwb
```

It is a description of a place, then, and not only a way to draw one quickly.
Whoever flies asks it what is solid. The shadows, the mirrors and the hollows
ask it, each at the size that will do. That a ray goes through it fast comes
of the same thing: what is known of a big piece need not be asked of every
voxel in it.

### A bit a voxel, two of them

One bit is there or not. The other is ink or paper, and says nothing till the
cell says what its ink and its paper are of. Each is a row of a table of
materials, so of one shape a cell can make a banded ball, or one of bars and
air: a colour that is 0 is none, and the eye, the light and whoever flies go
through it.

```image
docs/diagrams/voxel_cell.cwb
```

### What each int says

Five grids of 32 bit ints say all there is to a world. The table of materials
is one more, two ints to each. Whole, the five are 330 MB, most of that the two
bits of each voxel. They are only ever that while a world is made: what is kept
of them, and looked through, is a tree of 25 to 135 MB, see "The tree" below.

```image
docs/diagrams/voxel_bits.cwb
```

* **lamps**, an int a room: where in it a lamp hangs, and of what. 0 is a
  room with none. A place in a room is 7 bits. The bit left over x says the
  lamp is a small one, that over y that it is a box and no ball, a lantern a
  cell wide and two high, and that over z that the box is a panel, two cells
  square and one thick.

* **cells**, an int a cell. One with something in it has its ink and its
  paper, a bit for each of its 8 blocks that has anything, and three bits,
  `+vox_is`, that say if its voxels are of a smooth surface or a faceted one, and
  if it is split. One with nothing in it has no need
  of a colour, so the same bits say how open it is there instead: how many
  cells off the nearest thing is, 16 at most.

* **leans**, an int a block: the way out of what is solid, and how far off
  its surface is. What is faceted has the planes of its faces from them.

* What is smooth has a byte at each second voxel each way, how far off the
  surface truly is, `dist.shader`. A bit a voxel makes steps. This is what makes a ball
  round, and a mirror true. They are made for the tree alone, and never whole.

* **voxels** and **inks**, an int to a slab of 4 by 4 by 2, a bit a voxel.
  Two of them are a block, so two that are 0 are a block with nothing in it.

* **colours**, two ints a material: its colour, how much it mirrors, how
  sharp a light is in it, how it glows, of a lamp how strongly it lights what
  is about it, and how it is finished, `+vox_finish`, a bit for each way.

The bits in white are free. A cell has 5 of them in its first int and 1 in its second, and an empty one 16, for
what a cell might yet have to say: is it wet, how hard is it, what is the air
like there, who has been.

### The tree

Most of a world is air or the inside of something, and there is nothing to
say of a voxel there that its cell has not said. So a cell keeps its voxels only if it is in part
full, and its inks only if it is of two colours.

```image
docs/diagrams/voxel_tree.cwb
```

Every cell has two ints: its own, as above, and where in the pool what it
keeps is, with a bit for its voxels, one for its inks and one that it is split. An empty cell and one
that is full of one colour keep nothing, and are more than four cells in five.
What a ray asks first is the first int, so what is open or solid all through is
known without going any further.

How far off the surface is is kept apart. Eight of those are blended for a
place on what is smooth, and by the corner of a cell they are of eight cells,
and kept by the cell each would be behind a pointer to somewhere else. They are in
pieces of 16 voxels each way, two cells, 512 bytes each, and a table of 1 MB says
where each piece is. A piece is kept if a ray can come to a smooth surface within
reach of it: the look into hollows goes 15 voxels out, the furthest that
anything asks. All the rest lead to one piece that is deep in. The leans of
what is faceted are kept the same way, only by such surfaces, so most worlds have none.

A byte says 16 voxels each way, by the square of it, so by the surface it is
to the 50th of a voxel and far off to the 8th. How steep the field is where it was
asked is divided out, or a world whose field is not a true distance would be
met too soon or too late.

### A cell that is split

Two colours are few where a rail, its post and a tread meet, and a voxel is big
for what is close to. So a cell may be split: it has eight cells of its own,
each of 8 by 8 by 8 voxels half as big, with two ints that say of it what a
cell's do, and so a paper and an ink. How far off its surface is is kept for it
at every voxel, 11 each way, one past the cell to each side, so what is asked
near its wall asks no other. All that is one block in the pool, 42 units of 16
ints.

The cell's own voxels are kept too, the first unit of the block. They are what
is seen from further off than 512 voxels, where a pixel is wider than the half, what
the shade of it further off than 96 is by, and what a last glimpse in a mirror
has. So all that knows nothing of splitting sees a cell as any other.

What is built is of like parts, and two cells that come out the same are kept
the once. `split_prints.shader` boils each down to two ints, by its two colours and
how far off the surface is, and of what near to it, at each of its voxels, `(vox-same)` finds the kinds, and only one of each is made. A
library of books that was tried had 105,000 cells that were split, of 5,200 kinds, and its pool was 42 MB
where it had been 312. The rail of the marbles' gallery and the dial of the clock are split.

A world asks for it cell by cell, see "A new world".

### How big a world is

What is the same in every world is the 19 MB of the cells and the two tables. The rest is by what is there:

* The city, the station, the castle and the clock, of flat things for the most, have 6 to 8 MB more, and the marbles 14.

* The chapel, the garden and the shapes have 33 to 40.

* The isles have 64, and the halls, which have the most surface for their size, 116.

### Who fills them, and who asks

A world is a field, solid where that is below 0. A kernel on the GPU makes
each grid of it, more of them pack the grids in the tree, and each has those that ask it things.

```image
docs/diagrams/voxel_make.cwb
```

### A ray through it

A ray takes the biggest step that what it is in allows, up to 250 voxels at
once in the open, then a cell, a block, two voxels and one. By the time it
meets a surface it has come through the room, the cell and the block that
the voxel is of, and what each of them says is what the light is worked out
from.

```image
docs/diagrams/voxel_leap.cwb
```

In a cell that is smooth or faceted it does not stop at the face of a voxel. How far
off the surface is, blended of the eight bytes about it, is asked where the ray
goes into the voxel and where it goes out. If it is in the solid at the second,
the surface is between the two, and that is what it meets. If not, the ray goes
on through. The voxels only say where to look.
So those of what is smooth are carved a little fat, 0.9 of a voxel out past the
surface, or a ray could go by where it only just comes into one. What the voxels are for besides, whether a corner is
shut in, goes by those whose middles are in the solid. The surface is met a 50th of a voxel in, so where a floor ends just
where a smooth cell begins it is the floor's.

### How a place is lit

What is faceted has the eight blocks about a place, and they are not blended. Each has the
plane of one face. Where two blocks' ways out spread from one to the other the
planes meet at an edge, and the solid is what is under both. Where they close
in they meet in a corner, and it is what is under either. A face that is square
to the voxels is the voxels' own, so it goes on into crisp ones with no seam.

What a ray meets is one voxel, or a place on what is smooth. `lit.shader` works
out its light, in this order:

* **What it is of.** Its bit says ink or paper, its cell says which material
  that is, and the material's two ints say the rest. On what is smooth the
  eight voxels about it vote for ink or paper, so the line between the two is
  a curve and not a stair.

* **Which way it faces**, a voxel's face, a facet's, or on what is smooth the
  way that how far off the surface is goes up the fastest. That is by a curve
  through the 27 bytes about it: the eight alone have a crease at each
  second voxel, and a mirror shows them all. A sheet of panels or of a road's stones
  bends it a little.

* **The sun or the moon.** A ray goes that way for 512 voxels, and what is met
  near the end of that shades less. Through a clear pane it goes on, in the
  colour of the glass, up to six of them.

* **Hollows.** On a face, the voxels that stand over its four corners darken
  it. On what is smooth, two places over it are asked how far off all surfaces
  they are, and one that is nearer to something than to here is in a hollow.

* **Lamps.** Its own room and the 26 about it may have a lamp each. Each that
  reaches it, 124 voxels at most, has a ray of its own, and so has the
  craft's lamp.

* **The air about lamps.** The glow round a lamp has a sum along a ray that is
  known, so it is one look at each room that the ray goes through, and no
  steps.

* **What it mirrors.** What the material does not mirror is seen as it is lit.
  For the rest the ray goes on from there, the way it is mirrored, and all of
  this is done again. It stops at three mirrors, or when too little is left to
  see. The last of the three, and any that is less than a quarter of what is
  seen, is a glimpse, with no shadows of its own, as mirrors are most of what a
  frame costs. What mirrors at all mirrors more when it is looked along.

* **Glass** is not the end of a ray. A little of what is before it is seen in
  it, and the ray goes on through, tinted.

* **The haze**, the eighth power of how far off it is, so it is next to none
  for most of the way. In space there is none.

## Making more of it

The files are in `apps/demos/voxel`:

* `names.inc`: the sizes, the worlds, the materials and where each bit is, by
  name, for the Lisp and the shaders both. A number of the layout is written
  here and nowhere else.

* `grid.inc`: the table of materials, `*vox_stuffs*`, a world, `(vox-world)`,
  the kernels that carve one and pack it, `(vox-carve world scene)`, and what is
  there, `(vox-solid? world x y z)`.

* `child.lisp`, and `asked.inc`, what is asked of it and told back: the child
  that carves. The world is in shared memory and only its keys are mailed, so
  the app's own task never waits on the GPU's making of one.

* `field.shader`: the worlds. `lamps.shader`: the lamps they have.

* `carve.shader`, `cells.shader`, `inks.shader`, `leans.shader` and
  `room.shader`: a kernel for each grid, and the last for how open an empty
  cell is.

* `marks.shader`, `seen.shader` and `pieces.shader`: what of them has to be kept.
  `sums.shader` and `place.shader`: where it goes. `pack.shader`,
  `pack_dists.shader` and `pack_leans.shader`: the tree made. `tree.shader`: the
  tree read. `dist.shader` and `lean.shader`: what a byte and a lean say.

* `splits.shader`, `split_prints.shader`, `split_links.shader`, `split.shader`
  and `split_dists.shader`: the cells that are split listed, boiled down, led to
  the block of their kind, and that block made, its voxels and its distances.

* `lamp.shader`: what a voxel is, with the lamps: is one there, how its cell is,
  what it is of. `layout.shader`: where a place is in the grids, and the ways in and out of
  the cube. `march.shader`: the ray. `lit.shader`: the light of what it meets.

* `tumble.inc`: the things that move, and the voxels near them as boxes.
  `glass.inc`: panes that break. `stander.inc`, `works.inc`, `castle.inc` and
  `clock.inc`: what is made of them.

* `solids.shader`: which blocks of a world are solid, all that the physics asks of it.

* `app_impl.lisp`: the flying, the toolbar and the frames.

### A new world

1. Name it, at the end of `+vox_scene` in `names.inc`. The spinner and the
   number keys have it from that.

2. Say what it is in `field.shader`, by three functions that each have a line
   for every world. `field` is how far off what is solid a place is, below 0 in
   it. `matter` is what a place there is of, a `+vox_mat`. `manner` is whether
   its cell is smooth, `+vox_is_smooth`, `+vox_is_cut`, or 0 for one with crisp faces,
   and `+vox_is_split` with any of them for one that is to be split.

3. Say how it is entered, by a row of `*entries*` in `app_impl.lisp`: the
   place, the way faced, air or space about it, `+vox_sky`, the ways it
   ends, `+vox_ends`, 0 if it goes round every way, and how big a voxel is each
   way, `'(1 1 1)` for a cube.

```vdu
(list '(256 240 256) '(0.6 -0.2 0.8) +vox_sky_air +vox_ends_y '(1 1 1))
```

The three functions are given a place in voxels. The shapes and the entries are
in steps of `+vox_fine` voxels, 2 of them, so the cube is 512 steps each way. A
world that goes round has to be the same at both walls: its waves go a whole
number of times into 512, and what is picked by chance is picked by a place
that has gone round.

`matter` is right in the solid, but a voxel of what is smooth may be a little
out of it. In a world that is built, `(if (< (rail p) 0.0) wood stone)`, it says
nothing out there, so such a voxel is of what the nearest place on the surface
is. A world that says it by where alone, bands or chequers, is named in
`by-place`, and its voxels are of their own places: a line of colour that is
square to the grid is then drawn as true as it is.

A GPU's compiler puts all of `field` in wherever it is called, about a second
for each. What asks it of many places asks in a loop.

`field` need not be a true distance. How far off the surface is is worked out
from how steep it is, a voxel to each side.

### A new material

1. Name it, at the end of `+vox_mat`. There is room for 256.

2. Give it a row at the end of `*vox_stuffs*` in `grid.inc`, in the same order:
   its name, its colour, how much it mirrors and how sharp a light is in it, 0
   to 15 each, how much it glows, 0 to 255, how strongly it lights, 0 for what
   is no lamp, and how it is finished.

```vdu
(,+vox_mat_stone_green 0x1d5a44 3 14 0 0 ,+vox_finish_veined)
```

How it is finished is a bit for each way, `+vox_finish`: clear glass, a hull's
panels, veins, bricks, slabs, a road's grain, a tower's cladding, and lit by
night alone. The last goes with any other. The grain of wood is the bits of veins
and bricks, for what lies, and of veins and slabs, for what stands.

The sheets those are read from are in `data/`: `marble.cpm` the veins,
`walls.cpm` the bricks and the slabs, `road.cpm` the tarmac and `wood.cpm` the grain of wood, each by a
shader, `marble_bake.shader` say. `bake_sheets.lisp` makes them, and is run
again after a change to one. The panels are Fleet's.

### A new lamp

A world that says nothing of lamps has them hung in the open for it, a little
way off what is there. One that has its own says so in `lamps.shader`, where a
room is given and the int of its lamp is the answer, `(lamp-int in stuff)`, 0
for none. What a lamp is of has to be a material that lights. The shape is the
bits over its place, `+vox_lamp_small`, `+vox_lamp_box` and `+vox_lamp_flat`.
The voxels of a lamp are carved for it.

### How big a voxel is

A voxel need not be a cube. How big it is across, up and deep is the last thing
in a world's row of `*entries*`, `'(1 1 1)` for all of them now. It is each to
the others that counts: `'(1 2 1)` is twice as tall as it is wide, and `'(2 4 2)`
is the same. It is for real things, as a scan has slices further apart than the
dots in them.

It is of a world as a whole. The bits, the cells and the carving know nothing
of it: a place is always in voxels. What is true is each way, how far it is, how
fast the craft goes, how a lamp fades and which way a surface leans. The frame
turns a way into voxels once for a ray, by `to_voxels`, and not at each step, so
a picture takes as long as it did.

A sheet that is laid on, bricks or panels, is laid on the voxels, so it is
stretched with them and still ends where the cells do.

### Building to the grid

A cell has two colours, and how far off a surface is is known at each second
voxel, so what is built has to be laid out with them in mind, as a Spectrum's screen was.

* Flat things go on the lines of the cells, every 4 steps, and no cell is of
  more than two materials. One of three has a colour that is wrong, a square
  of it.

* A colour changes in the crease, where what is round meets what is flat, and
  not out on the flat. A circle of another colour on a floor is a stair, so
  a floor is of whole tiles.

* What is round is 8 voxels through at the least, and a sheet of glass 5. Between
  two places it is known at, a thinner one is lost, and has holes in it. In a cell that is
  split it is half of that. It is drawn where the field has it, so a post goes
  a little way into the floor it stands on.

* What is flat and square to the grid is crisp. An edge of colour that runs
  slantwise, a rib of gold in a vault, is put to the vote of the eight
  voxels about a place, `of-round`.

* A sheet that is laid on is of whole cells too. A cell is four courses of
  bricks, two bricks along, and a slab is two cells each way, so a course ends
  where a window does. It is one sheet on after another: where one jumps, to
  another design say, it is read as if from far off, and a line of dots shows.

* A room of lamps is 128 voxels and a lamp hangs 32 or more from its walls,
  as its glow is all in its own room. The city's crossings are at the middles
  of the rooms for that, so a lamp can be at a kerb.

* A lamp that is a box fills whole cells. The middle of a lantern is half a
  cell off the lines each way flat, and on one up. That of a panel is on the
  lines flat, and half a cell off up, so it lies against a ceiling.

* Where what is round goes into what is flat at a slant, the two make a ragged
  line. Seat it in something: the station's dome stands in a collar that goes
  straight down through the deck, and meets a square frame at each spoke. Let
  one thing go a little way into the other, never end just at it.

* Where three things meet, what a cell may be of is settled by its middle, not
  by each voxel: near a rib of the chapel's vault a cell is of gold and plaster
  and nothing else, and all round a window is of the one dressed stone.

* Cut stone is faceted, not smooth: a buttress, a roof, a spire. Its faces are
  flat to the edge and the edge is sharp, at any slope. Two solids of it have
  to go a little way into each other as well, as where they only touch each
  has a face inside the stone.

* What has sharp edges and is made smooth looks melted, and what is cut is clean
  only on flat faces: a curved band of it tears. So flat things go on the grid
  with crisp faces, and round ones are smooth.

* Where a thing is left out, as posts are for a way through, leave out the whole
  of it, or a slice of one hangs in the air.

* An edge that curves through a flat wall is a stair. Put a roll round it, as
  the chapel's arches and windows have: the roll is smooth, and hides it.

* What is of two colours, picked voxel by voxel, as grass is, is of one of them
  within a cell of anything else.

The tests ask the fields of the halls, the station, the city, the chapel, the castle, the clock, the marbles and the garden for cells, and
fail at one of more than two colours, `tests/apps/demos/voxel/field.lisp`.

## Things That Move

What is carved stays where it is. What moves is not voxels at all: each thing
is a few plain shapes put together, a ball, a box, a rod, a cone, a ring, each
of its own material, added to those before it, cut out of them, or melted into
them. A ray finds the things it is near by a nest of boxes, and then where it
meets one by how far off its shapes are, `docs/lisp/nest.md`. They are lit,
throw shadows and are seen in the mirrors as the world is.

They are moved by `lib/physics`, which takes the voxels near each as boxes, a
block of 32 by 32 by 32 at a time as something comes near it. In space nothing
falls, and they drift on as they were thrown. In the shapes, that go round every
way and have no floor, a ball falls the way that was down as it was thrown, into
the haze, and is gone. No more than 400 thrown are kept, the first the first to go.

What is at rest is asleep and costs next to nothing, and is woken by what comes
at it quickly. What comes to rest sleeps as soon as all that it lies by is still too, or
after a second and a half if they are not.

* `tumble.inc` is the things of a world: `(. tumble :put which at)` a loose one,
  `(:wall middle half)` a box that is met and not seen, `(:drive which at boxes)`
  one that goes where it is put and moves what it meets, as a wheel does, and
  `(:fire which from vel)` one thrown.

* `stander.inc` is a set of them that stands itself up again, `(. stander :set_of
  things)`: once one is well out of its place it is down, and a while after no
  more of it falls each goes back to where it was. `(. stander :pane_of d which at
  turn)` is a pane of glass that is made whole in the same way.

* `glass.inc` is glass that breaks, by `lib/wreck`, as Armour's buildings do: a pane
  is a mass of it, a shard a section and a bit a leaf, of a wreck in the same
  physics world as all else, 40 voxels to its metre. `(glass-kit stuff thick across
  up)` cuts a pane at the places given, each way, and is made once for all panes of
  that size: its shapes go on the end of the world's table, `(. tumble :glaze kit
  from)` says which they are, and `(. tumble :pane d which at turn id)` puts one up. A
  pane stays in its frame, whatever leans on it, till something comes straight at it at
  more than 60 voxels a second. It is broken as that is about to touch it, so what
  hit it goes on through and throws the shards about. To the physics a piece is a
  box, and what is seen has its corners a little out of that, the same for two
  side by side, so a pane that has just broken has only its cracks to show for it.

* `works.inc`, `castle.inc` and `clock.inc` are the three worlds that have them,
  each a class over that one, with a table of the shapes it is made of.

## What it costs

A world is 25 to 135 MB, by how much surface it has. It is made once, when it
is asked for, on an M4 Max in a tenth to a quarter of a second, and half a one for the station, once the kernels are built, and only read after
that, so a frame costs by the pixel: how many steps its ray takes, and how many
more rays what it meets asks for. While it is made its grids are on the GPU
whole, some 480 MB of its memory for that moment at most.

The tree is quicker to look through than the pictures the grids once were, for all that it has
more to follow, and so is how far off a surface is than the planes of blocks it
once was. On an M4 Max the frame of 1024 by 768 it takes longest over, in the halls,
went from 9.6 ms of the GPU to 8.7 by the first, and to 6.7 by the second.

On an M4 a frame of the station of 900 by 700 pixels takes 2 to 4 ms of the GPU,
and a window of 1036 by 851 is drawn 52 to 60 times a second, seen from
outside, in the five worlds that was tried in. The halls are the
slow one, for their mirrors. When it falls behind it draws each pixel fewer times, "AA" on the
toolbar, and more again when it can.

Voxels half as big cost a frame of that library 5 to 25 parts in 100 more than
the same views with none. The things that move cost the castle, 509 of them asleep,
0.45 ms of a frame, and the clock and the marbles, that never stop, 0.3 to 1.

The last way of drawing on the toolbar, how many steps each ray took, shows
where the time goes: the brighter, the more.

It needs a host and a GPU whose pixel shaders read buffers, host version 8 on.
The biggest buffer there is, the voxels as they are carved, is 128 MB, the most
that Vulkan promises.
