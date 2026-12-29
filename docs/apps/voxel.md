# Voxel

A 3D Spectrum. `Voxel`, in the demos, is a flight through a cube of space of
1024 voxels each way, a volumetric display with the ZX Spectrum's idea of
colour: a bit a voxel says if it is there, another if it is the ink or the
paper of its cell, and the attributes are the cell's, 8 by 8 by 8 voxels. No
triangle is drawn of any of it. A ray for each pixel goes through the bits
themselves, in shaders written in ChrysaLisp's own shader language.

## What is in it

* The cube goes round, each way that its world does: what flies out by one
  face comes in by the one opposite, and so does what is seen. The city
  and the halls have a top and a bottom, and the station has space on every
  side. The haze is thin for most of the
  way, and thick by the distance at which the same thing would be seen twice.
  The widest lenses do see one twice.

* Seven worlds: islands that hang in the air, caves, a city of brick,
  concrete and glass, a world of noise, one of shapes, halls of
  pillars and vaults by candlelight, and a space station with the Earth in its
  windows. The halls are of three storeys, each of its own marbles, with round
  wells that go down to a pool, and domes and towers on the roof. The city has
  towers of near 50 floors, the taller ones stepping in as they rise, bridges between them,
  pools on their roofs and tarmac streets, and as it gets dark its windows and
  its street lamps come on, a few floors and then a few more. Each world
  is carved on the GPU as it is asked for, from a field, solid where that is
  below 0.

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
  smooth. Each block of 4 by 4 by 4 keeps which way is out of it and how far
  off the surface is, and the ray meets that surface, not the voxel's face.

* Light: the sun by day and the moon by night, with their shadows, corners
  and hollows that are darker, and lamps in the worlds, balls and square
  lanterns, room for 512 of them, each with shadows of its own and the air aglow about it.

* The craft's own lamp, a beam ahead, brighter as the night comes on.

## Using it

* The toolbar: the world, 1 to 7; hold it still or go on; how it is drawn,
  all of it, no shadows, no occlusion, plain, or how many steps each ray
  took; who flies it, itself or you; the craft's lamp; and the song before,
  play or pause and the song after, of the user's Jukebox favourites.

* The slider under it: the time of day.

* `1` to `7` are the worlds, `L` the lamp, `Esc` holds it still, `-` and `=`
  are slower and faster, and the wheel is the lens, nearer or further.

* The pointer turns it, the more the further from the middle, W and S thrust
  it on and back, A and D to the sides, E and Q up and down, and the left and
  right arrows roll it. Any of the keys that fly it takes it over from
  itself. It slides along what it meets.

* The window's max and min buttons: a size up or down of three, 640 by 480,
  1024 by 768 and 1280 by 960.

Where it was, the way it faced, the world, the lens, the lamp, the time of
day and the rest are kept in the user's `voxel.tre`.

## What the space is made of

The cube is not one grid but a grid in a grid in a grid, and each has its own
to say of the world, at the size that is right for it. Light changes from
room to room, so a room of 128 voxels has it. A material goes over a wall and
not a speck, so a cell of 8 has that. Which way a surface faces is a thing of
its shape close by, so a block of 4 has that. All that is left for a voxel is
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

Five pictures of 32 bit ints hold a world, 330 MB of them, most of that the
two bits of each voxel. The table of materials is one more, two ints to each.

```image
docs/diagrams/voxel_bits.cwb
```

* **lamps**, an int a room: where in it a lamp hangs, and of what. 0 is a
  room with none. A place in a room is 7 bits, and the bit left over x says
  the lamp is a small one, and that over y that it is a lantern.

* **cells**, an int a cell. One with something in it has its ink and its
  paper, a bit for each of its 8 blocks that has anything, and a bit that
  says its voxels are of a smooth surface. One with nothing in it has no need
  of a colour, so the same bits say how open it is there instead: how many
  cells off the nearest thing is, 16 at most.

* **leans**, an int a block: the way out of what is solid, and how far off
  the surface truly is, to a small part of a voxel. A bit a voxel makes
  steps. This is what makes a ball round, and a mirror true.

* **voxels** and **inks**, an int to a slab of 4 by 4 by 2, a bit a voxel.
  Two of them are a block, so two that are 0 are a block with nothing in it.

* **colours**, two ints a material: its colour, how much it mirrors, how
  sharp a light is in it, how it glows, of a lamp how strongly it lights what
  is about it, and how it is finished, `+vox_finish`, a bit for each way.

The bits in white are free. A cell has 7 of them, and an empty one 16, for
what a cell might yet have to say: is it wet, how hard is it, what is the air
like there, who has been.

### Who fills them, and who asks

A world is a field, solid where that is below 0. A kernel on the GPU makes
each picture of it, and each has those that ask it things.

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

In a cell that is smooth it does not stop at the face of a voxel. The leans
of the eight blocks about it, mixed by how near each is, say where the
surface goes through, and that is what it meets.

## How it is done

The files are in `apps/demos/voxel`. `names.inc` has the sizes and the names
the Lisp and the shaders share, and `grid.inc` the table of materials,
`*vox_stuffs*`, and the pictures and the kernels that fill them, `(vox-carve
pictures scene)`. `march.shader` is the ray, and `lit.shader` lights what it
meets and sends it on from a mirror.

A new world is a field in `field.shader`: how far off a place is, `field`,
what it is of there, `matter`, and is it smooth, `manner`; its name in
`+vox_scene`, and a row of `*entries*` in `app_impl.lisp`: where it is entered,
the way faced, air or space about it, and which ways it ends, `+vox_ends`. The field and the
entries are in steps of `+vox_fine` voxels, 2 of them, so the cube is 512 of
those each way.

The sheets are in `data/`, `marble.cpm` the veins, `walls.cpm` the bricks and
the slabs, and `road.cpm` the tarmac, each by a shader, `marble_bake.shader`
say. `bake_sheets.lisp` makes them, and is run again after a change to one.
The panels are Fleet's.

### Building to the grid

A cell has two colours and a block has one lean, so what is built has to be
laid out with them in mind, as a Spectrum's screen was.

* Flat things go on the lines of the cells, every 4 steps, and no cell is of
  more than two materials. One of three has a colour that is wrong, a square
  of it.

* A colour changes in the crease, where what is round meets what is flat, and
  not out on the flat. A circle of another colour on a floor is a stair, so
  a floor is of whole tiles.

* What is round is two blocks through at the least, 8 voxels. A thinner one
  has not the leans to be smooth by.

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

The tests ask the fields of the halls, the station and the city for cells, and fail at one of
more than two colours, `tests/apps/demos/voxel/field.lisp`.

It needs a GPU that takes a picture 8192 pixels wide, as Metal does and
Vulkan need not.
