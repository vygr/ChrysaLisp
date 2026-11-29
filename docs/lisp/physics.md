# A World of Things

The library is `lib/physics/world.inc`, `Physics`. It is an author's world
of things over the two utilities under it: a Mover, `docs/lisp/move.md`, for
where each thing is and how it moves, and a Collide, `docs/lisp/collide.md`,
for what it meets. An app that has a world of things uses this and no
Mover or Collide glue of its own.

It is not a solver. What two things do as they meet is the author's, a
handler of their two kinds that answers with kicks and shoves; with no
handler they are bounced and shoved apart. The library does what is heavy
and the same in every app, in VP where it pays, and the app scripts what
happens.

```vdu
(import "lib/physics/world.inc")
(defq world (Physics (doubles (n2d 1000) (n2d 1000) (n2d 1000)) (n2d 62.5)))
(defq rock (. world :add :rock place rock_shape :scale +double_3 :drift vel :tumble :t :mass (n2d 27)))
(. world :on :rock :ship (lambda (rock ship way depth stands) ...))
(. world :step dt)
```

## The World

*	`(Physics wrap cell [every roam])`, a world round so far each way, a
	vec3, 0 a way it does not wrap, of cells so big. `every`, its things
	are met every so many steps, a part of them each step, 1 if not said: a
	world of many slow things. `roam`, its things go on past the box and
	are not brought back into it, only met round it: an endless world whose
	chunks come round again.

*	`(. world :mover)` and `(. world :collide)`, the two under it, for all
	it has no method of its own for.

A cell is best about twice as big as most of the things: a thing is filed
in every cell its box covers, and a sweep looks only in a thing's own
cells.

## Things

*	`(. world :add kind place shape [key val ...])`, a thing of a kind, the
	author's own symbol, at its place, a doubles the world holds and moves.
	Its number is given back, the Mover's body's.

*	`(. world :remove thing)`.

A shape is what `(bound-bake)` gives of a mesh, `(centre turn bound)`, or a
bound alone, `(:sphere r)` or `(:box hx hy hz)`, or `:nil`: a thing of no
shape only moves, and meets nothing.

| Key | What it is |
|---|---|
| `:scale` | its size, 1 if not said |
| `:drift` | its velocity, the author's own doubles to share, or new |
| `:tumble` | `:t` to turn as it spins, the world following it |
| `:spin` | its tumble, the author's own to share |
| `:shove` | what it is still to be moved by, the author's own to share |
| `:turn` | turned so and still |
| `:follow` | a quaternion of the author's it is turned as, held |
| `:mask` | what it meets, those whose mask shares a bit, 1 if not said |
| `:info` | what the author has it carry |
| the rest | any of the Mover's numbers, `:mass` `:drag` `:bounce` and so on |

*	`(. world :shape thing shape [scale])`, another shape from now, its mesh
	come. `(. world :scale thing scale)`, so big from now, made so in
	place. `(. world :follow thing q)` and `(. world :mask thing mask)`, 0
	a thing that is away for a while.

*	`(. world :info thing [info])`, what the author has a thing carry,
	anything, given or read.

*	`(. world :kind thing)` `(. world :body thing)` `(. world :bound thing)`
	`(. world :aabb thing)`.

## Meeting

*	`(. world :on kind_a kind_b fnc)`, what two kinds do as they meet,
	`(fnc a b way depth stands)`: `a` of the first kind, the way from a to
	b of length 1, how deep one is in the other, and how many steps the
	test stands for. `:nil` in place of a function is the bounce two kinds
	with no handler have.

*	`(. world :gather kind_a kind_b) -> nums`, the pairs of two kinds not
	told one at a time but gathered: after each step the nums holds them,
	three numbers a pair, a, b and how many steps. For what is done to all
	of them together, a pull, by `(. mover :attract)` or the author's own.

Two things that meet with neither are bounced apart and shoved out of each
other, the lighter the more, by the Mover's hit.

## Senses

A sense is a ball round a thing that says what is in it and pushes
nothing: a pull, a field, a beam's reach, a zone.

*	`(. world :sense thing kind reach [mask every]) -> sense`, a sense of a
	kind of its own, so a handler or a gather of that kind and another is
	told what is in it. `every`, how many steps between its looks.

*	`(. world :keep sense) -> nums`, what is in the sense kept: the nums
	holds the things in it as of its last look, with no handler run.

*	`(. world :senses thing)`.

A thing need not be an object. One of no shape, with a sense round it kept
and its `:info`, is a place that knows what is near it: the middle of a
cluster, a station, a trigger.

## A Static World

*	`(. world :fix group kind place shape [:scale :turn :mask]) -> id`, a
	thing that never moves, a stone, a wall, of a group, the author's key.

*	`(. world :unfix group)`, all of a group gone.

A chunk of a world made as it is wanted is a group, fixed as its mesh
comes and let go of together. Fixed things never meet each other. What
meets one is bounced off it all of the way, or told to a handler of its
kind.

## Looking

*	`(. world :near place r [mask])` and `(. world :within region place
	[mask sensors turn])`, the things a ball or a region meets, each
	`(thing depth way)`.

*	`(. world :cast from way far [r mask])`, what a ray, or a ball swept
	along it, meets first, `(thing t)` or `:nil`.

*	`(. world :view eye sides far [mask sensors])`, the things an eye sees
	any of: no further than `far` and not out past any of `sides`, a
	doubles, three numbers a side, the way in of a plane through the eye,
	of length 1. A nums of the things, the same one each time, and `(.
	world :ways)` the way to each and how far, four numbers each.

An app asks the world. It does not scan its own list of things for what is
near, what is in a blast or what the frame sees.

## The Step

`(. world :step dt)` is `(. world :move dt)`, every thing moved on and the
bounds kept as they move and turn, then `(. world :meet)`.

The meet is one sweep, in VP. It makes the grid of the broad phase of the
things as they are, then for each thing due looks in its own cells: the
boxes square to the world, then how far apart two are against how far both
reach, then their bounds. What it finds it deals with itself: a pair
gathered goes to its nums, what a sense keeps to its nums, a pair with no
handler is bounced, and a pair of a sense that nobody is told of is let go
of. Only a pair with a handler comes back to Lisp, to be told.

## Meshes Made by Children

A mesh made by a child of a farm is baked there, `lib/physics/bake.inc`:
`(bake-mesh verts stride [centred])` gives the shape as bytes to send with
the mesh, and `(bake-of data)` the shape of them, and how far the mesh
reaches. The app adds the thing, or gives it its shape, as the reply comes.

## Speed

On an M4, the microseconds of a frame:

| A world | Things | Microseconds |
|---|---|---|
| sparse, drifting, its sweep | 500 | 20 |
| | 2,000 | 90 |
| | 8,000 | 433 |
| | 32,000 | 2,200 |
| balls filling a fifth of it, bouncing, its meet | 500 | 90 |
| | 2,000 | 476 |
| | 8,000 | 2,134 |

A look of a ball of 40 in the sparse worlds takes under a microsecond at
any of those sizes. `physics/test_world` checks the class.
