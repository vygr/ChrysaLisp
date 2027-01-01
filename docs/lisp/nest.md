# Boxes In Boxes

What does this line go through, and what is this place near? A shot asks it of
a tower, a ray of a scene, a bolt of a fleet. With a few boxes each can be
tried. With a thousand it takes a structure, and `lib/nest/` is the one for
all: a nest, boxes in boxes, each round those in it, till a box has one thing
in it.

```lisp
(import "lib/nest/nest.inc")

;two boxes, 1 each way, at 0 and at 4 along x
(defq lohi (doubles 0d 0d 0d 1d 1d 1d
		4d 0d 0d 5d 1d 1d)
	rows (nest-of lohi)
	;a line along x through both
	from (doubles -2d 0.5d 0.5d)
	way (doubles 1d 0d 0d))

(nest-ray rows from way 10d)
;box 0 at 2 along, then box 1 at 6, or a hair before it
```

`lohi` is a doubles, six a box, its low corner then its high, and a box's
number is where it is in them. That is all most users need.

## What It Is

A flat run of rows, eight floats each: a box's low corner, its **skip**, its
high corner, and its **leaf**, the number of the thing in it and one more, or 0
if what is in it is more boxes.

```vdu
row  box            skip  leaf
0    all of them     5     0
1      a and b       4     0
2        a           3     1
3        b           4     2
4      c             5     3
```

Here a, b and c are things 0, 1 and 2. `(nest-leaf rows row)` takes the one off
again, and gives -1 for a box of more boxes.

The first box in a box is the next row. The skip is the row to go on from if
there is nothing to be had in this one. So it is gone through from the first
row to the last, never back, with no stack and nothing kept but which row it
is at: the next row if the box is met, the skip if not. A shader on the GPU
does that as well as VP on the CPU, and both have the same rows.

How the rows are laid out hangs only on how many things there are, not on where
they are. That is what makes it cheap for things that move:

*	`(nest-cut boxes) -> (ids firsts)` puts things that are near each other
	together, and says how many of each box of them are in the first of its two:
	it is cut where the sides of the two, each by how many are in it, come to the
	least. So a floor is by itself, and not in a box with a few of the small
	things on it. They are sorted each of the three ways once, and those orders
	parted as a box is cut, never sorted again. In VP, `(nest-parted)`, 0.27 ms
	for 900 on an M4. `(nest-of)` uses it.

*	`(nest-rows ids firsts) -> rows` lays the rows out, cut so.

*	`(nest-fit rows boxes) -> rows` fits every box to what is in it, 4
	microseconds for 1,500.

As things move only the last is done again. An order that is old is never
wrong, its boxes are only bigger than they might be, so it is made again now
and then.

`boxes` is a floats. `(nest-singles lohi)` makes one of doubles, each side a
hair further out, so nothing is missed for being rounded.

## Asking

```vdu
(nest-ray rows from way far) -> ((along id) ...)
(nest-within rows low high) -> (id ...)
```

`(nest-ray)` is each box a line goes into before `far`, the nearest first, and
`(nest-within)` each that has some of itself in a box. A box is not the thing:
the thing is then met as whoever made it says. If it is met nearer than the
next box, none after that need be tried.

Where only the first thing is wanted, and trying one is dear, they are gone
through one at a time, `far` coming in as they are met:

```vdu
(defq row 0)
(while (setq row (nest-met rows row from way far))
	(when (defq along (thing-meet (nest-leaf rows row) from way far))
		(setq far along best (nest-leaf rows row)))
	(++ row))
```

`(nest-touch rows row low high)` is the same of a place. Among 1,500 boxes the
nearest box a line meets is found in 3 microseconds, and what is near a place
in a sixth of one.

## Links For A Ray

The skips take a ray through the boxes in the one order, whichever way it goes.
`(nest-links rows) -> links` gives each row eight more, one for each way a ray may
go along x, y and z: the row to go on to when done with this one, the nearer of two
always first, and -1 when there are no more. So a shader that is after the nearest
thing is soon at it, and never goes back up to find its way.

Links are by where the boxes are, so they are made again as the boxes are fitted:
9 microseconds for 353 things. Old ones still come to every row, in a worse order.
The leaf of a box of more boxes then says which way its two lie, as a number below
0, and `(nest-leaf)` is still -1 of it.

## Things That Come And Go

`Nest`, `lib/nest/boxes.inc`, keeps the boxes, and does the ordering and the
fitting when they are next asked for:

```vdu
(Nest) -> nest
(. nest :put lo hi) -> id
(. nest :move id lo hi) -> nest
(. nest :drop id) -> nest
(. nest :rows) -> rows
```

A number stays a thing's own till it is dropped. `Hulls`, `docs/lisp/physics.md`,
is made of these: a nest of a hull's solids, a nest of hulls, and a hull may be
a nest of more. Each is in a frame of its own, so what holds many things is
moved by moving the one, and nothing inside is fitted again.

## Things Made Of Shapes

`lib/nest/shape.inc` is for what a ray is to see that is no mesh: a shape of up
to ten parts, each a box, a ball, an ellipsoid, a rod, a cone, a wedge, a ring, a gear, strands, a band,
a twist, a sheet or a sponge.

```lisp
(import "lib/nest/shape.inc")
;a block with a ball cut out of it, the cut of another material
(defq marble 1 gold 2)
(nest-shape (nest-part +nest_kind_box marble '(4 4 4))
	(nest-part +nest_kind_ball gold '(5) '(0 4 0) +nest_join_cut))
```

A part is put to those before it: added, cut out of them, kept only where both
are, or melted into them. A last one may leave no more of it than a shell. What
each is of is a number, the app's own, and a cut may show another material.

What is said of how soft a part is put, after how it is put, is how far a melt runs,
and how round the edge of a cut is, or of what is left where both are. With none said
a cut is sharp. So each of the three ways to put two solids together, one with the
other, one out of the other, and only where both are, can be sharp or soft.

A part's edges may be rounded, and that is over its size: a box of 4 rounded by 1
is 5 to its faces. For what is stacked or stood on a floor there is `(nest-block
stuff half round)`, a box that is so big with its round edges, not over them. Two
of those side by side, half and half apart, touch, and are not in each other.

What is round is best turned, as on a lathe, `lib/nest/turned.inc`: one shape from its
side, a stroke at a time from its foot up, as smooth as can be however near it is seen.
It is not one of several parts. The men of the games at a table are.

```vdu
(nest-turned stuff 12 '((:to 2 12) (:bead 2 1) (:ease 20 5 -1.5 0) (:dome 8)))
```

That is a rim, a bead round it, a neck that is hollow and a round top. `(:to high out)` is
straight, `(:step out)` flat, `(:bead high more)` and `(:cove high less)` go out and in
again, `(:ease high out lean lean2)` is a curve, `(:ball big high)` a ball, `(:dome high)` ends it
and `(:stuff num)` is what those after it are of.

A gear is as big round as the middle of its teeth, half so thick, with so many
teeth, `(list big half teeth)`. Two go round in each other if the sizes of both
are as their teeth are. `(nest-gear-boxes radius half teeth inner)` is the boxes
the physics may meet it by.

Strands are two that go round one another as they go round a ring, `(list radius out thick
turns)`: seven turns is a rope, and one and a half a knot, as with a half over the two
are the one. A band is as wound, `(list radius half thick turns)`, and with half a turn has
only the one side; strands of the same radius and turns, as far out as it is wide, are its
edge. A twist is a square post, `(list half high turns)`. A sheet is all that is to the one
side of one that never meets itself, `(list wave out)`, and has no end, so it is cut out of
another part or put where both are: a ball with one side, less another a little further in, is
a ball of a thin sheet, each side of a material of its own. A sponge is a cube with holes
through it and through all that leaves, `(list half times)`.

```lisp
(import "lib/nest/shape.inc")
;a ball of a thin sheet, one side of a material and the other of another
(defq marble 1 gold 2)
(nest-shape (nest-part +nest_kind_ball marble '(28))
	(nest-part +nest_kind_sheet marble '(21 1) '(0 0 0) +nest_join_both)
	(nest-part +nest_kind_sheet gold '(21 -1) '(0 0 0) +nest_join_cut))
```

What some planes leave of a block is one part, however many its sides, `(nest-planes stuff
mid half round planes)`: each plane is a way of length 1 and how far along that from the middle
of the shape, eight at the most, `round` is how round the edges between them are, and `mid`
and `half` are a box round it all. A cut stone made so is a fraction of the work of a block cut
by blocks.

```lisp
(import "lib/nest/shape.inc")
;a cube with its corner at one end cut off, its edges round
(nest-shape (nest-planes 1 '(0 0 0) '(4 4 4) 0.5d
	(list (list (doubles 1d 0d 0d) 4d) (list (doubles -1d 0d 0d) 4d) (list (doubles 0d 1d 0d) 4d)
		(list (doubles 0d -1d 0d) 4d) (list (doubles 0d 0d 1d) 4d) (list (doubles 0d 0d -1d) 4d)
		(list (doubles 0.57735d 0.57735d 0.57735d) 5d))))
```

A ray meets these by steps, with a ring and a gear, so one costs more than a shape of rods,
cones and blocks, and a solid part for the physics is cut up in boxes.

Where eight are too few, or a cut is to go through all of them, there is a solid:

```vdu
(nest-solid (shape ...) [(shape ...) soft cut_soft]) -> shape
```

The first are put together, running into each other as softly as is said, and the
second are cut out of all of it, the edges of the cuts as soft as is said last. It
has a nest of its own for each, so of a hundred only those by a place are looked at.
It is put as any shape is, but not in another solid.

`nest.shader` goes through the rows, and `shape.shader` says how far off a shape
a place is and which part it is of. `(nest-leaves)` is how far on a ray that is in a thing
comes out of it, for glass that bends what is seen through it. An app sends two buffers, `(nest-sent)` and the
shapes, and has `(nest-met)` in its shader.

How a ray meets a shape is worked out as the shape is made, and is in it, a `+nest_by`:

*	**whole**: one box, not turned in itself, its edges round or not, or one ball. By one
	formula.

*	**spans**: a line goes into each part of it once and out once, so where it does is a
	formula for each. The ray goes to the first part it is in, out of all that is cut there,
	and on so till nothing is cut where it is. The way it faces there is exact too, that of
	the part it is on.

*	**shared**: what is in every one of its parts, each put to the first by
	`+nest_join_both`, a cut stone or a lens. A ray goes in by the last of them it goes
	into, and out by the first it comes out of.

*	**steps**: any other, gone along as far at a time as the equation says there is nothing
	nearer. It is the slowest.

A shape is met by spans if its parts are only put together, none rounded and none a ring or
a gear, and a solid if all its shapes are and neither what runs into each other nor its cuts
are soft. So what a scene has a lot of, or is seen all over, walls, arches, pillars and
towers, is best made so: to cut one thing from another use `(nest-solid)`, not a part that
is cut, and leave its edges sharp.

A thing is a shape in a place, `(nest-thing at turn shape big own [also stuff])`,
turned, so big, with two numbers of the app's, and what all of it is of, if that is
not for its shape to say. `(nest-run at rows links things)` is one run of them,
and `(nest-sent runs)` all there are with a head to each: what is still, the
lamps, and what moves, as it alone is sent again each frame. A fourth, if there
is one, is what casts the shade of what moves in place of that, and is not seen:
a few plain boxes, say, whose shade is soft, about many blocks with round edges.
Those may be in each other: a place has as much of the light as the one that
covers the most of it leaves.

`(nest-sent runs (x y z))` is of a world that goes round, so far from its middle to each
side: what goes out by one is in by the other. A ray goes on from side to side, eight times
round at most, and a place is by a thing if it is by it over a side. 0 is a way it does not
go round.

## What Stands Still

`Scenery`, `lib/nest/scenery.inc`, is the things of a scene that do not move, each
shape kept once however often it is put:

```vdu
(Scenery [base round]) -> scenery
(. scenery :shape shape) -> id
(. scenery :put id at [:turn q :big num :stuff num :own num :also num]) -> scenery
(. scenery :lamp at stuff size [own]) -> scenery
(. scenery :box) -> :nil | (lo hi)
(. scenery :sent) -> floats
(. scenery :solids step (lambda (region at turn))) -> scenery
```

A `round` is for a world that goes round, as `(nest-sent)` has it, and what lies over a side
of it is put by the other too.

`Nest-sender`, `lib/nest/sender.inc`, has it in the shared memory a GPU reads, with what
moves after it, `(Nest-sender shapes stays room [gen])`. There are two of what moves, so
a frame still being drawn is not written over: `(:turn)`, then `(:put at run)` as often as
there is something to write, and `(:reads)` is what the next frame is given.

`(:solids)` is each box and ball that a physics may meet of it. They are made of the
shape by `(nest-solids shape step)`, `lib/nest/solids.inc`: a box and a ball are as
they are, a rod is three boxes, a cone is twelve that lean as its side does, with a disc for
its foot and a ball for its point, so what is on it slides or rolls down, and what is cut, sloped or melted is asked of the
same equation the shader has, run on the CPU, a cell so big at a time, and the
cells that are in it are joined up to boxes. So what is met is what is seen, to
within a cell.

Voxel's scenes are all made so, `docs/apps/voxel.md`.

## Drawing It

`Lit`, `lib/nest/lit.inc`, draws such a world on the GPU, by `lib/nest/lit.shader`: a sun whose
shadows are soft, lamps, how open a place is, mirrors, glass that is thin and glass that is solid and
bends what is seen in it, and the edges smoothed. Voxel and Chess are both drawn by it.

```vdu
(lit-render canvas) -> render
(Lit render [(name ...)]) -> lit
(. lit :materials (name ...)) -> lit
(. lit :draw vals reads rays +smooth [pictures]) -> lit
(. lit :draw_still vals reads [anew pictures]) -> num
(lit-eye eye forward right up lens w h [parallel]) -> ((name val) ...)
```

What a leaf is of is a number: one of `*vox_stuffs*`, `lib/nest/stuff.inc`, or from
`+vox_mat_own_first` on one of the app's own. Those are materials of the one palette,
`lib/gpu/materials.inc`, by their names, `:ivory`, `:onyx`, `:ruby`, and an app gives others with no shape
made again. `lib/gpu/shaders/material.shader` works out what each kind is like, and any shader may
import it.

How smooth it is as it moves, and then held still, is left to `Smooth`, `lib/gpu/smooth.inc`:
`(ui-smooth-bar)` is its three buttons, nothing, edges and all, and one of how many rays: `A` for
as many of four as keep up with the display, or so many whatever that takes. Held still it is
the best there is either way.

```vdu
(Smooth lit (list *smooth* *rays*) [kept]) -> smooth
(. smooth :kept) -> (+smooth rung rays)
(. smooth :draw vals reads moving [pictures]) -> smooth
(. smooth :frame cpu gpu) -> smooth
(. smooth :fit rate) -> :t | :nil
(. smooth :pick) -> smooth
(. smooth :next) -> smooth
(. smooth :force rays) -> smooth
(. smooth :best?) -> :t | :nil
(. smooth :status) -> str
```

The `vals` are the inputs of the shader by their names, and all it can do is asked for so:

*	`look`, a `+vox_look`, and `mirrors_deep`, how many mirrors are seen each in the one before. Two
	are as many as are noticed.

*	`(def lit :glass (list meets edge turns))`, how deep a frame of what moves looks into glass and
	mirrors: how many things a ray meets, and one more of an edge, and how often one in solid glass is
	turned back by its sides. It is most of what a picture of glass costs. `10 10 6` is all there is,
	which what is held still always has; `10 2 6`, if it is not said, looks the same and a set of
	crystal is 40 frames a second by it in place of 27, `5 2 3` is near to it and 43, and `3 1 1` is 59
	and dull.

*	`parallel`, the eye's rays side by side, for a view from a corner or straight from above with
	nothing smaller for being further off.

*	`(def lit :sun_wide 0.05d)`, how wide the sun is for how far off what is in its way is, and so how
	soft its shadows are, 0.02 if it is not said.

*	`(def lit :beam_far far :beam_big big :beam_cone (doubles edge full))`, how far the lamp of `beam_at`,
	`beam_way` and `beam` reaches, how big round it is, and the cosines of where its light ends and is full. One
	with a size has shadows as soft as the sun's. It is a craft's lantern if nothing is said, and a point.

*	`backdrop`, what the eye itself sees where there is nothing, so that a room may be dark to look at
	and light in all that shines.

With nothing moving, `:draw_still` is smoothed all over at once, four rays to every pixel, adds one more
each time it is called, and says how many they have had. Anew, it begins again, as what is seen is another.

`(nest-scaled shape big [(lambda (stuff)) -> stuff])` is a shape made bigger, and of other stuffs. One that is
`:put` with a `:big` is as deep a colour as it was before, if it is of glass, and one made bigger is deeper.

## When Not To

*	**Many small things that all move and all meet each other** are a
	`Collide`'s, a grid. A thousand balls among 8,000 still boxes take it 0.17
	ms, and asking a nest for each ball 0.44.

*	**Things on a board or a map** are found by the square they are in.
