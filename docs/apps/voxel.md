# Voxel

A 3D Spectrum. `Voxel`, in the demos, is a flight through a cube of space of
1024 voxels each way, a volumetric display with the ZX Spectrum's idea of
colour: a bit a voxel says if it is there, another if it is the ink or the
paper of its cell, and the attributes are the cell's, 8 by 8 by 8 voxels. No
triangle is drawn of any of it. A ray for each pixel goes through the bits
themselves, in shaders written in ChrysaLisp's own shader language.

This is in five parts: what there is to see and how to fly it, what the space
is made of, how a ray goes through it and is lit, how to add a world, a
material or a lamp of your own, and what it costs.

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

* Light: the sun by day and the moon by night, with their shadows, corners
  and hollows that are darker, and lamps in the worlds, balls, square lanterns
  and flat panels, room for 512 of them, each with shadows of its own and the
  air aglow about it.

* The craft's own lamp, a beam ahead, brighter as the night comes on.

## The Worlds

1. **Isles**: islands that hang in the air, grass over earth over rock, with
   striped hoops between them and a gold ball in each hoop.

2. **Caves**: one cave that goes on every way.

3. **City**: towers of near 50 floors, the taller ones stepping in as they
   rise, of brick, concrete and cladding, with glazed bridges between them,
   pools and masts on their roofs, and tarmac streets with painted lines and a
   lantern at each corner. As it gets dark its windows and its street lamps
   come on, a few floors and then a few more.

4. **Noise**: what a noise makes of the whole cube.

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

9. **Library**: books on every wall, and no end to it. Galleries of brass
   and marble round a well, eight storeys high, and reading rooms with a table under a
   lamp, turn about, with a door in the middle of each wall and coloured glass
   in the head of it. Each book is as high and as thick as it is, and most
   are in sets.

10. **Garden**: what a voxel can be, on plinths that grow out of the floor, and
   no end to it. A gold knot hangs over a pool with ripples on it, and
   round that are a ball made four ways, smooth, in cut faces, in voxels and in
   whole cells; a ball of the one sheet, copper on the one side and jade on the
   other, that never meets itself; drops of chrome run together; a twisted
   post; balls in balls with a light in the middle; a band with only the one
   side; a sponge, holes in holes, with a bite out of it; and a knot in a bubble. Ropes of
   stone go up out of the hills and over the ways to the next garden.

The caves, the noise, the isles, the shapes and the library go round every way. Leaves and
grass are left as voxels with their edges, and what is built is flat and crisp
or smooth and round.

## Using it

* The toolbar: the world, 1 to 10; hold it still or go on; how it is drawn,
  all of it, no shadows, no occlusion, plain, or how many steps each ray
  took; who flies it, itself or you; the craft's lamp; the world from outside;
  and the song before, play or pause and the song after, of the user's Jukebox
  favourites.

* The slider under it: the time of day.

* `1` to `9` are the worlds, `0` is the tenth, `O` goes outside and back in, `L` is the lamp,
  `Esc` holds it still, `-` and `=` are slower and faster, and the wheel is the
  lens, nearer or further.

* The pointer turns it, the more the further from the middle, W and S thrust
  it on and back, A and D to the sides, E and Q up and down, and the left and
  right arrows roll it. Any of the keys that fly it takes it over from
  itself. It slides along what it meets.

* The window's max and min buttons: a size up or down of three, 640 by 480,
  1024 by 768 and 1280 by 960.

* By itself it flies on while the way is open, and turns to where it is open
  furthest when it is not.

Where it was, the way it faced, the world, the lens, the lamp, the time of
day, whether it was outside and the rest are kept in the user's `voxel.tre`.

## From Outside

`O` cuts the world out of itself: a cube of 1024 voxels each way, first seen
from the side its light is on. It keeps the sky it has: the halls, the city and
the others of the air hang in that, by day and by night, and the station in
space, with the stars and the planet.
By itself the craft goes round it. Any key that flies takes it over, and then
it can go in by one face, through the world, and out by another. `O` again puts
the world back, and the craft in it.

A world is cut clean where the cube ends. A hill that goes on past the wall is
seen in section, in the colours it has inside, so the caves are a slab of rock
sawn through and the halls are a doll's house, all their storeys at once.

A world that ends may be left without `O`, by the walls it ends at: the station
by any of them, to look back at it, and the city, the halls, the chapel and the garden by the top. In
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
of them, and looked through, is a tree of 25 to 130 MB, see "The tree" below.

```image
docs/diagrams/voxel_bits.cwb
```

* **lamps**, an int a room: where in it a lamp hangs, and of what. 0 is a
  room with none. A place in a room is 7 bits. The bit left over x says the
  lamp is a small one, that over y that it is a box and no ball, a lantern a
  cell wide and two high, and that over z that the box is a panel, two cells
  square and one thick.

* **cells**, an int a cell. One with something in it has its ink and its
  paper, a bit for each of its 8 blocks that has anything, and two bits,
  `+vox_is`, that say if its voxels are of a smooth surface or a faceted one. One with nothing in it has no need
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

The bits in white are free. A cell has 6 of them in its first int and 2 in its second, and an empty one 16, for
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
keeps is, with a bit for its voxels and one for its inks. An empty cell and one
that is full of one colour keep nothing, and are about four cells in five even of the caves, and more of the rest.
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

What is the same in every world is the 19 MB of the cells and the two tables. The rest is by what is there:

* The city, of flat things, and the station have 6 MB more.

* The chapel, the garden, the shapes and the library have 31 to 45.

* The isles have 55, and the noise, the caves and the halls, which have the most
  surface for their size, 104 to 112.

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
  see. What mirrors at all mirrors more when it is looked along.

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

* `field.shader`: the worlds. `lamps.shader`: the lamps they have.

* `carve.shader`, `cells.shader`, `inks.shader`, `leans.shader` and
  `room.shader`: a kernel for each grid, and the last for how open an empty
  cell is.

* `marks.shader`, `seen.shader` and `pieces.shader`: what of them has to be kept.
  `sums.shader` and `place.shader`: where it goes. `pack.shader`,
  `pack_dists.shader` and `pack_leans.shader`: the tree made. `tree.shader`: the
  tree read. `dist.shader` and `lean.shader`: what a byte and a lean say.

* `layout.shader`: where a place is in the grids, and the ways in and out of
  the cube. `march.shader`: the ray. `lit.shader`: the light of what it meets.

* `app_impl.lisp`: the flying, the toolbar and the frames.

### A new world

1. Name it, at the end of `+vox_scene` in `names.inc`. The spinner and the
   number keys have it from that.

2. Say what it is in `field.shader`, by three functions that each have a line
   for every world. `field` is how far off what is solid a place is, below 0 in
   it. `matter` is what a place there is of, a `+vox_mat`. `manner` is whether
   its cell is smooth, `+vox_is_smooth`, `+vox_is_cut`, or 0 for one with crisp faces.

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
night alone. The last goes with any other.

The sheets those are read from are in `data/`: `marble.cpm` the veins,
`walls.cpm` the bricks and the slabs, and `road.cpm` the tarmac, each by a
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
  two places it is known at, a thinner one is lost, and has holes in it. What is smooth is
  drawn a little thinner than it is, 0.9 of a voxel on each side.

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

* An edge that curves through a flat wall is a stair. Put a roll round it, as
  the chapel's arches and windows have: the roll is smooth, and hides it.

* What is of two colours, picked voxel by voxel, as grass is, is of one of them
  within a cell of anything else.

The tests ask the fields of the halls, the station, the city, the chapel, the library and the garden for cells, and
fail at one of more than two colours, `tests/apps/demos/voxel/field.lisp`.

## What it costs

A world is 25 to 130 MB, by how much surface it has. It is made once, when it
is asked for, in a tenth to a third of a second on an M4 Max once the kernels are built, and only read after
that, so a frame costs by the pixel: how many steps its ray takes, and how many
more rays what it meets asks for. While it is made its grids are on the GPU
whole, some 480 MB of its memory for that moment at most.

The tree is quicker to look through than the pictures the grids once were, for all that it has
more to follow, and so is how far off a surface is than the planes of blocks it
once was. On an M4 Max the frame of 1024 by 768 of the nine first worlds it takes longest over, in the halls,
went from 9.6 ms of the GPU to 8.7 by the first, and to 6.7 by the second.

On an M4 a frame of the station of 900 by 700 pixels takes 2 to 4 ms of the GPU,
and a window of 1036 by 851 is drawn 52 to 60 times a second, seen from
outside, in the five worlds that was tried in. The caves and the halls are the
slow ones, the rock for how long a ray is among it and the halls for their
mirrors. When it falls behind it draws each pixel fewer times, "AA" on the
toolbar, and more again when it can.

The last way of drawing on the toolbar, how many steps each ray took, shows
where the time goes: the brighter, the more.

It needs a host and a GPU whose pixel shaders read buffers, host version 8 on.
The biggest buffer there is, the voxels as they are carved, is 128 MB, the most
that Vulkan promises.
