# Voxel

`Voxel`, in the demos, is a flight through scenes that are made of nothing but
leaves. A leaf is a box of any size, turned any way, with one shape in it that
there is an equation for: a ball, a block, a rod, a wedge. All the leaves of a
scene are in one tree of boxes. A ray for each pixel goes down that tree to the
leaf it meets, and that says where the surface is, which way it faces and what
it is of. No triangle is drawn of any of it.

What moves is leaves too, in the same tree, and the physics meets the same
shapes that are seen. So the castle's walls can be knocked down, and the ball
that did it has them in its mirror.

This is in five parts: what there is to see and how to fly it, what a scene is
made of, how a place is lit, how to add a scene, a material or a lamp of your
own, and the things that move.

## The Scenes

1. **Shapes**: a sea of shapes with no end to it and no floor, that goes round: out by
   one side is in by the other. Balls, rings, cubes, cubes cut to slats, a ball melted
   into a ring, rings linked in each other, a block bored through each way and one with
   a ball taken out of the inside of it, with lamps between them all. A ball that is
   thrown falls the way that is down in the view, till the air has it.

2. **Marbles**: a machine of marbles in a hall of arches. Balls roll down half
   pipes to a wheel that lifts them back to the top. One starts a curl of
   dominoes, dots and all, that stand themselves up again once they are down,
   as does a wall of blocks.

3. **Clock**: a clock as high as a house in a cabinet of walnut and glass. Its
   wheels are in each other's teeth and go round as its pendulum lets them, and
   its hands are at the time it is. Two more wheels lie on the floor, with wooden
   soldiers that ride round on the bigger. A pane that is hit breaks into shards,
   and those into bits as they land, and after a while it is whole again.

4. **Castle**: a yard with a round tower to each corner, a gate with an arch
   through it, and a great hall, its windows of stained glass, its slate roof on
   beams and pillars. The ramparts, the teeth of the towers and a tower in the
   yard are of loose blocks, and can be knocked down, and the glass breaks along
   its leads. Each stands itself up again a while after it has stopped falling.

5. **Pillars**: a hall of pillars with no end to it along its floor, that goes round as the
   shapes do but not up and down. A vault with ribs of gold is over a floor of dark
   tiles and light, with wells open to the sky over pools, lamps on chains, and copper
   domes with an eye in them, that are seen from over the roof too.

6. **City**: 64 plots of a city that goes round along its streets. Towers of brick,
   concrete and glass, square and round, step in as they go up to pools, tanks, masts,
   domes and spires, with bridges of glass between some, a tall one that swells and comes
   to a point, parks with ponds, parked cars whose paint has
   flakes of metal in it, and street lamps. Traffic goes round it on the left, keeps off the
   car ahead, stops at the signals, and turns left at some. A ball in its way is knocked
   along. The windows of brick and of concrete are set back in their walls, those of glass
   towers flush. By night each window comes on by itself, and the cars' lamps.

7. **Garden**: what a leaf can be, on plinths, and no end to it along the ground. A gold
   knot hangs over a pool with ripples on it, and round that are a ball made four ways,
   smooth, in cut faces, in small cells and in big ones; a ball of the one sheet, copper on
   the one side and jade on the other, that never meets itself; drops of chrome run
   together; a twisted post; balls in balls with a light in the middle; a band with only
   the one side, and one edge; a sponge, holes in holes, with a bite out of it; and a knot in
   a bubble. Ropes of stone go over the ways to the next garden, with a hill and a tree in
   blossom where four of them meet.

8. **Glass**: what solid glass does to what is behind it. On plinths, before a wall and a
   row of columns, a ball that has it all upside down, a block of bottle glass, a lens, a
   cut stone and a ring. In front of those are three balls alike but for how much each
   bends, as water does, glass and a diamond, and one of chrome.

9. **Crown**: a crown on a cushion of purple velvet, with a gold cord and tassels, on a
   table of pale marble, with candles about it that are lit by night. Cut stones are strewn
   over both, of four cuts and nine kinds, each bending light as much as the real one
   does and lying on a side of its own, and a string of pearls goes over the cushion's
   edge.

## Using It

* The toolbar: the scene, by its key; the mirrors, how many are seen each in the one before
  it, 1 to 3; hold it still or go on; how it is drawn, all of it, no shadows, no
  occlusion or plain; what of it is smoothed, nothing, its edges or all; who flies it, itself or you; the
  craft's lamp; and the song before, play or pause and the song after, of the
  user's Jukebox favourites.

* The slider under it: the time of day.

* `1` to `9` are the scenes, `L` is the lamp, `Esc` holds it still, `-` and `=`
  are slower and faster, and the wheel is the lens, nearer or further. A second
  after it is held it stops drawing, till what is seen is changed.

* The pointer turns it, the more the further from the middle, W and S thrust
  it on and back, A and D to the sides, E and Q up and down, and the left and
  right arrows roll it. A turn does not lean it over, and let go of a roll it comes
  slowly level again. Any of the keys that fly it takes it over from
  itself. It slides along what it meets.

* The left button throws a steel ball to where the pointer is, a press a ball.

* The window's max and min buttons: a size up or down of three, 640 by 480,
  1024 by 768 and 1280 by 960.

* By itself it flies on while the way is open, and turns to where it is open
  furthest when it is not. A scene may be left by any side, and left to itself out
  there the craft heads back in.

Where it was, the way it faced, the scene, the lens, the lamp, the time of
day and the rest are kept in the user's `voxel.tre`.

## What A Scene Is Made Of

### A leaf

A leaf is a thing that is put in a place, and says:

* **which shape** is in it, and where, how it is turned, and how big it is made.
  One shape may be put any number of times, and is kept once.

* **what it is of**, a material. Each part of a shape has its own, or the leaf
  says one for all of it, so one block does for a wall of many stones.

A shape is up to ten parts, each a box, a ball, an ellipsoid, a rod, a cone, a
ring, a gear or a wedge, put to those before it, cut out of them or melted into
them. Where that is not enough there is a solid: any number of shapes put
together, with any number more cut out of all of them. The long wall of the castle's hall is one, a
box with five arches cut out of it. `docs/lisp/nest.md`, "Things Made Of
Shapes", has all of these.

Leaves need know nothing of each other. Two may be in the same place, and the ray
has the nearer. Only what cuts another, or melts into it, has to be linked with
it, and that is what a shape and a solid are.

### The tree

The boxes round the leaves are put in boxes, two at a time, up to the one round
them all. A ray that misses a box misses all that is in it. There is no grid, so
nothing has to be of a size, or to line up, and nothing is kept of what is
empty: all that stands still of the castle is 51 leaves of 17 shapes, 6 KB of them.

There are three trees in what the shader is sent, one after another:

* **still**, laid out the once as the scene is entered.

* **lamps**, each in a box as big as it lights.

* **moves**, sent again each frame. Its boxes are fitted again as things
  move, and which is with which is worked out again now and then.

### Where a ray meets a leaf

The ray is put in the leaf's own frame, so what is turned costs no more than
what is square.

* A leaf that is one box or one ball is met by a formula, and so is the way it
  faces. The edges of a box may be round.

* One whose parts a line goes into and out of once, blocks, rods, cones, wedges and
  balls put together or cut out of each other with sharp edges, is met by a formula
  for each part, and the way it faces is exact too. Walls with arches, vaults,
  towers and pillars are all so.

* Any other, a ring, a gear, a knot, a sponge, or what is rounded or melted, is gone through by steps,
  each as far as the equation says there is nothing nearer, till it is at the surface.
  The way it faces is by how that changes about the place.

## How A Place Is Lit

`lit.shader` works out the light of a place in this order:

* **What it is of**, a row of the table of materials: its colour, how much it
  mirrors, how sharp a light is in it, how much it glows and how it is finished.
  Veins, bricks, a road's stones and the grain of wood are sheets laid on it, by
  where it is in the leaf, or in the world for a wall of many leaves whose
  courses are to go on from one to the next. Two materials stand for others by where
  in the world the place is: a floor of tiles with lines round its bays, a vault with its
  ribs, a street with its lines and crossings, and the front of a tower with its windows, so
  that a tower is a few leaves however many windows it has.

* **The sun or the moon.** A ray goes that way for 512 units, and what is met
  near the end of that shades less. Glass in the way gives the light its
  colour, and it goes on, so the hall's windows lie in colours on its floor. Its edge is
  soft, `(thing-lets)` of `lib/nest/nest.shader`: a box covers more of the sun the
  further in from its edge the ray goes, which is had from where that goes in and out, over how
  wide the sun is from there, and a shape met by steps says how near the ray came to it. What all
  of them cover is added, and a loose box is no softer than a part of how thick it is, or light would
  come through a wall where two blocks meet. The edge of a hole that is cut in a thing, an arch, is
  sharp.

* **Hollows.** Two places over it are asked how far off all else is, and one that
  is nearer to something than to here is in a hollow.

* **Lamps.** Each whose box it is in has a ray of its own, and so has the craft's.

* **The air about lamps.** The glow round a lamp has a sum along a ray that is
  known, so it takes no steps.

* **What it mirrors.** The ray goes on from there, the way it is mirrored, and all of
  this is done again, for as many mirrors as the toolbar says, or till too little is
  left to see. The last of them, any that is less than a quarter of what is seen, and
  any far off is a glimpse, with no shadows of its own. What mirrors at all
  mirrors more when it is looked along.

* **Glass** is not the end of a ray. A little of what is before it is seen in
  it, and the ray goes on through, tinted, from where it is out of the pane.

* **Solid glass** bends it. The ray is turned as it goes in, by how much slower light is
  in it than in the air, and as it comes out, and where it meets a side from within too
  much along to get out it is turned back in, six times at the most. It is tinted by how
  far it went in there for how big the thing is, so a small stone is as red as a great one. Where it comes out is by a formula, for a ball, a block, or what is
  in every one of its parts, as a lens and a cut stone are. All its colours are bent alike.
  What the sun does through it is only near enough: brighter behind the middle of it.

* **Velvet** is dark looked straight into and bright where it is seen from the side, as its
  pile is.

* **The haze**, more the further off it is. In space there is none.

## How Its Edges Are Smoothed

A ray goes by the middle of a pixel, so an edge is a stair. There are two ways to mend that,
and the toolbar has both:

* **All of it**: the frame is drawn two, three or four times, each moved a part of a pixel,
  and what is shown is their mean.

* **Its edges**: the frame is drawn the once, and then again with that frame to read. A pixel
  that is like the four by it is as it was. What is left, the edges, has one, two or three
  rays more and is the mean of them. It is the light that is looked at, so the
  edge of a shadow, the lines of a pattern and what is in a mirror are smoothed too. What is
  thinner than a pixel, and was met by no ray, is not found.

Which of one to four it is goes by the time the GPU has, in either way, and is the "AA" of the
toolbar. It is to keep up with the display: less under 50 frames a second, and more only where
the GPU has time in hand. The edges cost less for the same picture: on an M4 at 1280 by 960 the sea of shapes is
3.7 ms with none of it smoothed, 6.2 with its edges at two and 10.7 at four, where all of it is
drawn two and four times. It is not a tenth of the cost, though a tenth of the pixels are edges,
as a GPU has pixels in hand by the block, and all of a block waits for the one that has more to
do.

The render is a `:flat` one, `(Render-tris canvas vfile pfile :flat)`, with no depth and one
sample a pixel, as there is no triangle whose edge is to be smoothed. With the four samples of a
render of triangles the same shader took 17.4 ms on that M4, not 3.7.

## Making More Of It

What is the app's own is in `apps/demos/voxel`:

* `scenes.inc` the scenes, what stands still of each, and the table of them.

* `works.inc`, `castle.inc` and `clock.inc` what is loose in them, and `traffic.inc` a city's
  cars and signals.

* `tumble.inc` what is thrown and what falls, `glass.inc` a pane that breaks and
  `stander.inc` a figure that stands.

* `heard.inc` what is heard of them.

* `app_impl.lisp` the window, the flight and the frame.

The rest is the library's, `lib/nest`, as the games at a table have it too: the tree, the
shapes and what stands still; `stuff.inc` the table of materials, and `lit_names.inc`
their names; and `lit.shader` the light, with `space.shader` for the sky of a scene in
space and `given.shader`, what is laid on what.

### A new scene

1. Write what puts its leaves, a function that is given a `Scenery`. A place is
   from the middle of the floor, whose top is at 0, and 40 units are a metre.

```vdu
(defun scene-yard (scenery)
	(scene-block scenery +vox_mat_grass '(300 8 300) '(0 -8 0))
	(defq ball (. scenery :shape (nest-shape (nest-part +nest_kind_ball +vox_mat_gold '(20)))))
	(each (# (. scenery :put ball (vec3-of %0 20 0))) '(-60 0 60))
	(scene-lamp scenery +vox_mat_lamp_warm 6 '(0 90 0)))
```

2. Name it, at the end of `+vox_scene`, and give it a row at the end of `*scenes*`: that
   function, the class of what is loose in it or `:nil`, what is about it,
   `+vox_sky_air` or `+vox_sky_space`, how far it is from its middle to where it goes
   round along x, y and z, `(list 512 0 512)` say, 0 a way it does not and `:nil` if it goes
   round none, where it is entered and the way that is faced there. In
   space nothing falls.

In a scene that goes round a leaf may lie over a side, and is there by the other too, and
far off is hidden by the haze before a thing would be seen twice. How far round it is has to
be so many whole sheets of all that is laid by the world, 64 units for bricks and slabs, 32 for
a road, or they jump at the side. The veins are made to fit, `(sheet-by)` of `given.shader`.

The key, the spinner and the physics follow from that. There is nothing to say
of what is met: `(. scenery :solids)` makes boxes and balls of the same shapes,
and one that is cut or sloped is cut up in boxes 4 units across.

`(scene-block)` is one block there the once. For more of one kind make the shape
once and put it as often as it is wanted, turned by `:turn`, of another material
by `:stuff`, bigger by `:big`. `:also 1` lays a material by the place in the
world.

### A new material

1. Name it, at the end of `+vox_mat`. There is room for 256.

2. Give it a row at the end of `*vox_stuffs*` in `stuff.inc`, in the same order:
   its name, its colour, how much it mirrors and how sharp a light is in it, 0
   to 15 each, how much it glows, 0 to 255, how strongly it lights, 0 for what
   is no lamp, and how it is finished. Of what is clear the number for how strongly it
   lights is how much slower light is in it, `+vox_slow_water`, `+vox_slow_glass`,
   `+vox_slow_diamond` or 100 times what a book says, and 0 for a pane, that is too thin
   to bend what is seen through it.

```vdu
(,+vox_mat_stone_green 0x1d5a44 3 14 0 0 ,+vox_finish_veined)
```

How it is finished is a bit for each way, `+vox_finish`: clear glass, a hull's
panels, veins, bricks, slabs, a road's grain, a tower's cladding, and lit by
night alone. The last goes with any other. The grain of wood is the bits of veins
and bricks, for what lies, and of veins and slabs, for what stands. A car's paint, flakes of
metal under a clear coat, is Drive's, `lib/gpu/shaders/paint.shader`: name one in the group
`coat` of `+vox_mat`. Leaves, rough and mottled, are those of the group `leafy`: the sheet of a
road's grain, laid on from three sides and a patch of its own to each tree. `water` has ripples, that go on as time does.

The sheets those are read from are in `lib/nest/data/`: `marble.cpm` the veins,
`walls.cpm` the bricks and the slabs, `road.cpm` the tarmac and `wood.cpm` the grain of wood, each by a
shader, `marble_bake.shader` say. `bake_sheets.lisp` makes them, and is run
again after a change to one. The panels are Fleet's.

### A new lamp

`(scene-lamp scenery stuff size at)` is a lamp and the ball that is seen of it.
The material has to be one that lights. One of another shape is `(. scenery
:lamp at stuff size)`, and any leaf put there for what is seen.

## Things That Move

What is loose is leaves as well, a run of the same tree that is sent again each
frame. They are lit, throw shadows and are seen in the mirrors as all else is.

They are moved by `lib/physics`, which has all that stands still as boxes and
balls from the moment a scene is entered. Those cost next to nothing, as nothing
asks of them but what comes near. No more than 400 thrown are kept, the first the first to
go, and one that is far out of the scene is gone.

How one is met is said by the table of the shapes, `(Tumble ((shape kind) ...))`: a `:ball`
rolls, a `:thing` is the box round it, a `:tile` is one that slides on its own kind, and a
`:solid` is all the boxes and balls that `(nest-solids)` makes of its shape. The last is for
what a box is wrong for: a ball rolls down the roof of the castle's tower, a cone, where it lay
in the air on the box round that.

What is at rest is asleep and costs next to nothing, and is woken by what comes
at it quickly. What comes to rest sleeps as soon as all that it lies by is still too, or
after a second and a half if they are not.

* `tumble.inc` is the loose things of a scene: `(. tumble :put which at)` puts one,
  `(:wall middle half)` a box that is met and not seen, `(:drive which at boxes)`
  one that goes where it is put and moves what it meets, as a wheel does, and
  `(:fire which from vel)` one thrown.

* `stander.inc` is a set of them that stands itself up again, `(. stander :set_of
  things)`: once one is well out of its place it is down, and a while after no
  more falls each goes back to where it was: fifteen seconds, `:down_for`, after the
  last of all that is down has fallen, and all of it together, as what fell of one
  may lie where another stands, and two things let go of in each other burst apart.
  One on its way is met by nothing, and is as solid as ever once it is there.
  So nothing is built in anything else either: blocks are `(nest-block)`, as big as
  they are stacked, their round edges and all. `(. stander :pane_of d which at
  turn)` is a pane of glass that is made whole in the same way.

* `glass.inc` is glass that breaks, by `lib/wreck`, as Armour's buildings do: a pane
  is a mass of it, a shard a section and a bit a leaf, of a wreck in the same
  physics world as all else, 40 units to its metre. `(glass-kit stuff thick across
  up)` cuts a pane at the places given, each way, and is made once for all panes of
  that size. Of several stuffs, one to a shard, it is leaded, as the castle's windows
  are, and breaks along that first. Its shapes go on the end of the table of them, `(. tumble :glaze kit
  from)` says which they are, and `(. tumble :pane d which at turn id)` puts one up. A
  pane stays in its frame, whatever leans on it, till something comes straight at it at
  more than 60 units a second. It is broken as that is about to touch it, so what
  hit it goes on through and throws the shards about. To the physics a piece is a
  box, and what is seen has its corners a little out of that, the same for two
  side by side, so a pane that has just broken has only its cracks to show for it.

* `works.inc`, `castle.inc` and `clock.inc` are what is loose in scenes 2, 4 and 3,
  each a class over `stander.inc`'s, with a table of the shapes it is made of.

* `traffic.inc` is what moves in the city. A car is so far on along a lane, one of the
  eight roads each of four ways. Every fourth frame it looks about it and picks how much
  faster or slower to get, by the intelligent driver model of Treiber, Hennecke and Helbing:
  the more it slows the nearer the car ahead, or the stop for a crossing, and the faster it
  comes up to that. It goes over a crossing only in its road's turn, once whoever turns before
  it is round, and if there is room beyond, so none is left stood in the middle. It is
  put where it goes by `(. tumble :drive ...)`, and moves what it meets.

### What is heard

A thing that goes another way than it did a frame ago, by more than falling would have it, met
something, and how much is how hard. `(. tumble :heard)` is all that knocked since it was last
asked, and `(. tumble :sound hard at kind big)` is anything else to be heard, a pane that breaks
or a tick of the clock.

`heard.inc` makes sounds of them. What a thing sounds as is by the material of the first part
of its shape, `*heard_as*`: metal, wood, a tile or glass, and stone for all else. It is as loud
as it was hard and near, lower the bigger it is, and from its side of the view. No more than
three are played each 40 ms, the loudest, or a wall that comes down would be a buzz. The
recordings are `*heard_files*`, of `media/sounds/`.

## What It Needs

A host and a GPU whose pixel shaders read buffers, host version 8 on. When the GPU
falls behind it draws each pixel fewer times, "AA" on the toolbar, and more
again when it can.
