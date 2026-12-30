# Boxes In Boxes

What does this line go through, and what is this place near? A shot asks it of
a tower, a ray of a scene, a bolt of a fleet. With a few boxes each can be
tried. With a thousand it takes a structure, and `lib/nest/` is the one for
all: a nest, boxes in boxes, each round those in it, till a box has one thing
in it.

```lisp
(import "lib/nest/nest.inc")

;two boxes, 1 each way, at 0 and at 4 along x
(defq lohi (doubles +double_0 +double_0 +double_0 +double_1 +double_1 +double_1
		+double_4 +double_0 +double_0 +double_5 +double_1 +double_1)
	rows (nest-of lohi)
	;a line along x through both
	from (doubles +double_-2 +double_1/2 +double_1/2)
	way (doubles +double_1 +double_0 +double_0))

(nest-ray rows from way +double_10)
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

*	`(nest-order boxes) -> (id ...)` puts things that are near each other
	together. It is the slow part, 11 ms for 1,500.

*	`(nest-rows ids) -> rows` lays the rows out.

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
to eight parts, each a box, a ball, an ellipsoid, a rod, a cone, a ring or a gear.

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

A gear is as big round as the middle of its teeth, half so thick, with so many
teeth, `(list big half teeth)`. Two go round in each other if the sizes of both
are as their teeth are. `(nest-gear-boxes radius half teeth inner)` is the boxes
the physics may meet it by.

`nest.shader` goes through the rows, and `shape.shader` says how far off a shape
a place is and which part it is of. An app sends two buffers, `(nest-sent rows
things)` and the shapes, and has `(nest-met)` in its shader. Voxel's falling
things are these, `docs/apps/voxel.md`.

## When Not To

*	**Many small things that all move and all meet each other** are a
	`Collide`'s, a grid. A thousand balls among 8,000 still boxes take it 0.17
	ms, and asking a nest for each ball 0.44.

*	**Things on a board or a map** are found by the square they are in.
