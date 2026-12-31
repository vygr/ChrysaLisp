# Collision

`lib/physics/collide.inc`, `Collide`, keeps the bodies of a world in a
grid, and answers what is in a region, what a ray meets first, and which
bodies touch.

It is the layer under `Physics`, `docs/lisp/physics.md`, which is what an
app with things in it uses: kinds, handlers, senses and a static world are
there. This is for what the world does not cover, and for how it works.

A body is an id, a centre, a bound, a turn, its type, the app's bits of
what it is, and its mask, the types it meets. How it moves and what a
touch does are the app's.

```lisp
(import "lib/physics/collide.inc")
(bits +type 0 (bit rock crate))
(defq world (Collide +double_4)
	rock (. world :add (doubles +double_0 +double_0 +double_0) (list :sphere +double_1) +type_rock)
	crate (. world :add (doubles +double_3 +double_0 +double_0) (list :box +double_1 +double_1 +double_1) +type_crate))
(. world :move crate (doubles +double_2 +double_0 +double_0))
(length (. world :pairs))
```

## Bodies

*	`(Collide cell [wrap])`, a world in a grid of cells so big, and, for one
	that goes round, how far round it is each way, a vec3, 0 a way it does
	not wrap.

*	`(. world :add centre bound type [sensor turn mask]) -> id`. A bound
	is a ball, `(:sphere r)`, or a box, `(:box hx hy hz)` its half sizes.
	Its type is always said; its mask, the types it meets, -1 all if not
	said; neither is 0. Two bodies may meet if each is of a type the
	other's mask has; a sensor meets what its mask has and is met by
	nothing. A look, `:near` `:within` `:view` `:cast`, finds the bodies
	of the types its mask has, -1 all if not said.

*	`(. world :move id centre)`, `(. world :turn id turn)`, a quaternion,
	`lib/math/quaternion.inc`, or `:nil` square to the world, and `(. world
	:reshape id bound)`.

*	`(. world :remove id)`, its id used again for the next body.

*	`(. world :aabb id)`, the least and most corners of its box square to
	the world, kept as it moves, turns or changes.

Bodies moved in place, their centres the app's own doubles, are told to
the world before it is asked of them: `(. world :refile)`, which turns the
held bodies too, or `(. world :stale)`. `:pairs` needs neither.

## Owners and Sensors

A thing of the app's can have many bodies, an owner's:

*	`(. world :attach owner centre offset bound type [sensor turn fit
	mask])`, one at
	an offset from its owner's centre.

*	`(. world :move_owner owner centre [turn])`, all of them moved and
	turned together, each offset turned with the owner.

*	`(. world :aabb_owner owner)`, the box all of them are in.

*	`(. world :detach owner)`, all of them gone.

Bodies of one owner never meet each other. So a ship has a tight body to
collide with and a wide one for what is near it, and a long thing is a few
boxes along it. What the world gives back is bodies, by their ids; `(.
world :owner id)` is a body's owner.

A sensor is a body that says what is in it and never pushes. Two sensors
do not meet, and a ray goes through one: a trigger, a zone, the range of a
sound.

## Asking

*	`(. world :within region centre [mask sensors turn])`, the bodies a
	bound at a place meets, each `(id depth way)`: how deep, and the way
	from the place to it. Sensors only if asked. `(. world :holds? region
	centre id [turn])` says if a body is all in the region.

*	`(. world :near centre r [mask])`, `:within` a ball.

*	`(. world :view eye sides far [mask sensors])`, the bodies an eye sees
	any of, as `(. physics :view)`, and `(. world :ways)`.

*	`(. world :cast from way far [r mask]) -> (id t) | :nil`, what a ray, or
	a ball of r swept along it, meets first. The way is of length 1.

*	`(. world :pairs)`, every pair that touches, once, `(a b depth way
	stands)`, the way from a to b, and how many calls its test stands
	for.

*	`(. world :keep id) -> nums`, what a sensor has in it, kept by the sweep.

## Shapes

*	`(. world :bake verts [stride])`, a mesh's shape, `(bound-bake)` of
	`lib/physics/bake.inc`, `(centre turn bound)` in the mesh's own space:
	the least in volume of a box square to the mesh, a box square to the
	axes its vertices spread along most, and a ball.

*	`(. world :add_shape owner place shape :type [:mask :scale :spin
	:turn :sensor])`, a body of a shape: turned as a Mover's spin is, `:spin`,
	still, `:turn`, or not at all. A shape's middle off the mesh's origin is
	carried as an offset, turned with it.

*	`(. world :hold id src [fit offset])`, a body turned as the thing it
	follows is: `src` a doubles whose last four are a quaternion, a Mover's
	spin; `fit` a turn of its own after it; `offset` where its middle is in
	the thing. The world turns each held body as it refiles, in one native
	pass.

*	`(. world :narrow id fn [shape])`, a test of the body's exact shape,
	`(fn world a b) -> :t | :nil`, asked only of pairs whose bounds meet,
	and what it keeps for it, `(. world :shape id)`. It sees the names of
	whoever asked for the pairs, not the library's.

## How It Is Fast

There are three stages, and the first two are VP, `lib/physics/lisp.vp`.

The broad phase is a grid. A body is filed in every cell its box covers,
so two whose boxes meet share a cell. The grid is made in one go by a
counting sort, `(collide-file)`. A world that wraps every way, of no more
cells than twice its bodies, has a slot a cell; any other has its cells
hashed to twice as many slots as bodies, so the grid has no edge and is the
size of the bodies, not the world. A body that would cover more than 125
cells is a wide one, which every look takes. The grid is made before every
sweep, so it is never old.

```image
docs/diagrams/collide_grid.cwb
```

The sweep, `(collide-pairs)`, takes each body due and looks only in its
own cells and at the wide ones, at the bodies it leads by its rank, each
once though they share several cells. Their boxes are tested with no
branch; two further apart than both bounds reach go no further; then their
types and masks, owners and sensors, then their bounds, `(collide-meet)`: balls by
their distance, a ball and a box in the box's frame, two boxes by the
fifteen ways that could part them.

A look takes those in the cells a box round it covers, `(collide-look)`,
the wide ones, and those moved one by one since the grid was made; then
the rest of a `:within` is one call, `(collide-within)`, and of a `:view`
one, `(collide-view)`.

For a `Physics` world the sweep does more: `(. world :routes ...)` tells it
each body's kind and where a pair of two kinds goes, told, gathered
straight into a nums, or let go of; and `(. world :bounces block movers)`
gives it a Mover's own, so it bounces two with no handler itself.

Each native does the sums of the Lisp it took over, in its order, and the
tests in `tests/lib/physics/` hold it to what that Lisp gave, exactly. The
figures are in `docs/lisp/physics.md`.
