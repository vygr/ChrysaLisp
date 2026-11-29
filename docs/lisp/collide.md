# Collision and Space

The collision library is `lib/physics/collide.inc`. It keeps the bodies of a
world in a grid of space, and answers what is in a region, what a way meets
first, and which bodies touch, which have begun touching and which have
stopped.

It is one of the physics utilities of `lib/physics/`, each of use on its
own: this finds what touches, and `lib/physics/move.inc`,
`docs/lisp/move.md`, answers it, moving each thing. A world of things made
of the two is `Physics`, `docs/lisp/physics.md`, what an app with things
in it uses.

It holds only what that takes. A body is an id, a centre, a bound and a turn,
and a mask of what it may meet. What a body is, how it moves and what a touch
does are the app's. The library does the hard and regular work, the same in
every app, and the app scripts what happens.

## Bodies

```lisp
(import "lib/physics/collide.inc")
(defq world (Collide +double_4)
	rock (. world :add (doubles +double_0 +double_0 +double_0) (list :sphere +double_1))
	crate (. world :add (doubles +double_3 +double_0 +double_0) (list :box +double_1 +double_1 +double_1)))
(. world :move crate (doubles +double_2 +double_0 +double_0))
(length (. world :pairs))
```

*	`(Collide cell [wrap])`, a world whose grid has cells so big, and, for a
	world that goes on round, how far round it is each way, a vec3, 0 a way
	it does not wrap.

*	`(. world :add centre bound [mask sensor turn])`, a body, its id. A bound
	is a ball, `(:sphere r)`, or a box, `(:box hx hy hz)` its half sizes. Two
	bodies may meet if their masks share a bit, 1 if not said.

*	`(. world :move id centre)`, `(. world :turn id turn)`, a box turned by a
	quaternion, `lib/math/quaternion.inc`, or square to the world, `:nil`,
	and `(. world :reshape id bound)`.

*	`(. world :remove id)`, its id used again for the next body.

The library keeps each body's box square to the world, made again only as
it moves, turns or changes. `(. world :aabb id)` gives its least and most
corners, for the app's own use: what is on screen, a label, a grid of its
own.

## Owners and Sensors

A thing of the app's can have many bodies. `(. world :attach owner centre
offset bound [mask sensor turn])` adds one to an owner, at an offset from
its centre. `(. world :move_owner owner centre [turn])` moves and turns all
of them together, each offset turned with the owner. Bodies of one owner
never meet each other. `(. world :aabb_owner owner)` is the box all of them
are in, and `(. world :detach owner)` removes them all.

So a ship has a tight body to collide with and a wide one for what is near
it, and a long thing is a few boxes along it.

What the world gives back, from `:near`, `:within`, `:cast` and `:pairs`, is
bodies, by their ids, not owners: an owner's id is not its body's, as soon
as any owner has two. `(elem-get (get :owners world) id)` is a body's owner.

A sensor is a body that says what is in it and never pushes. Two sensors do
not meet, and a ray goes through one. A sensor's touches that begin and end
are things come into it and gone out of it: a buoy's zone, a trigger, the
range of a sound.

## Asking

*	`(. world :within region centre [mask sensors turn])`, the bodies a
	region meets, a bound at a place, each `(id depth way)`: how deep, and
	the way from the place to it. Sensors only if asked. What a buoy has
	near it, what a blast reaches. `(. world :holds? region centre id
	[turn])` says if a body is all in the region.

*	`(. world :near centre r [mask])`, `:within` a ball.

*	`(. world :view eye sides far [mask sensors])`, the bodies an eye sees
	any of, each as far as it reaches, a ball its reach, a box to its
	corner: no further than `far`, if over 0, and not out past any of
	`sides`, a doubles, three numbers a side, the way in of a plane through
	the eye, of length 1. A nums of their ids, the same one each time; `(.
	world :ways)` is the way to each and how far, four numbers each. What
	a frame draws.

*	`(. world :cast from way far [r mask])`, what a ray, or a ball of r swept
	along it, meets first, `(id t)`, or `:nil`. The way is of length 1. The
	sonar's ping, a line of sight, whether a way is clear to steer.

*	`(. world :pairs)`, every pair that touches, once, `(a b depth way)`,
	the way from a to b.

*	`(. world :touches)`, the pairs as `:pairs`, as `(began held ended)`:
	since it was last asked, those that began touching, those that still
	do, and those that stopped, each `(a b)`. A thud the once as a thing
	hits, a buoy turning colour as a thing comes near.

*	`(. world :keep id) -> nums`, what a sensor has in it kept: the nums
	holds the bodies in it as of the last `:pairs` it was due, filled by
	the sweep itself.

Bodies moved in place, their centres the app's own doubles, are told to
the world before it is asked of them: `(. world :refile)`, which turns the
held bodies too, or `(. world :stale)`. `:pairs` needs neither.

## How It Is Fast

No work is done in the narrow phase that the broad phase can save. There
are three stages, and all of the first two are VP, `lib/physics/lisp.vp`.

The broad phase is a grid of cells. A body is filed in every cell its box
square to the world covers, so two whose boxes meet share a cell. The grid
is made in one go by a counting sort, `(collide-file ...)`: how many in
each cell, where each cell's run begins, then each body to its place. A
world that wraps every way, of no more cells than twice its bodies, has a
slot of the table a cell; any other has its cells hashed to as many slots
as twice the bodies, so the grid has no edge and its size is the bodies',
not the world's. A body that would cover more than 125 cells is not
filed: it is with the wide ones, which every look takes. Making the grid
of 500 bodies takes 8 microseconds on an M4, and it is made before every
sweep, so nothing in it is ever old.

The sweep, `(collide-pairs ...)`, takes each body due and looks only in
its own cells and at the wide ones, at the bodies it leads, by its rank,
one number that is less for the body that leads, as `(:leads?)` says, each
once though it shares several cells. Their boxes are tested with no
branch, then the mid phase: two further apart than both bounds reach round
their middles go no further. Their masks, owners and sensors are as
`(:may?)` has them, and then their bounds are met. A wide body is tested
against every body, by `:doubles :box_near`.

A look, `:within`, `:near`, `:cast` and `:view`, takes those in the cells
a box round it covers, `(collide-look ...)`, the wide ones, and the bodies
made or moved one by one since the grid was made, as they are; then the
rest of a `:within` is one call, `(collide-within ...)`, and of a `:view`
one, `(collide-view ...)`. A look that covers more cells than there are
bodies takes them all.

The library keeps what the natives need flat, each body's half sizes,
reach, rank, mask, owner, box and turn, made again only as a body moves,
turns or changes. Only an app's narrow tests are Lisp, asked after, of
the pairs the native found.

A pair whose boxes meet is tested by its bounds: balls by their distance, a
ball and a box in the box's own frame, boxes by the fifteen ways that could
part them. That is a native too, `(collide-meet ba qa bb qb d) -> :nil |
(depth way)`, and so is the box square to the world a bound turned so is
in, `(collide-extent bound q [frame])`, made again only as a body moves,
turns or changes. Each does the sums of the Lisp it took over in their
order, and a test holds it to what that Lisp gave, exactly.

## Baked Shapes

An app need not say what shape its things are. `lib/physics/bake.inc`
bakes a mesh's bound the once, `(bound-bake verts [stride])`, of three fits
the least in volume: a box square to the mesh's own axes, as a modelling
tool lays a thing out; a box square to the axes its vertices spread along
most, their moments' axes by Jacobi's turns; and a ball, the less of two.
It gives `(centre turn bound)` in the mesh's own space, the turn `:nil` if
square to the mesh. A bound stays till the mesh changes shape: a thing
turning turns its bound, the world keeping its box square to the world.

```vdu
(defq rock_shape (. world :bake verts 7))
(. world :add_shape owner place rock_shape :scale bulk :spin spin)
(. world :add_shape key at stone_shape :scale bulk :turn (quat-axes-turn a up b))
```

`(:bake)` is the bound of a mesh, `(:add_shape owner place shape [:scale
:spin :turn :mask :sensor])` a thing of it: held at its place, turned as a
Mover's spin is, `:spin`, still, `:turn`, or not at all. A shape's middle
off the mesh's origin is carried as an offset, turned with the thing; a
mesh the app makes, as Space's rocks, can instead be put about its bound's
middle before it is drawn, and has none.

## Held Turns

`(. world :hold id src [fit offset])` has a body turn as the thing it
follows does: `src` a doubles whose last four are a quaternion, held, a
Mover's spin; `fit` a turn of its own after it; `offset` where its middle
is in the thing, its centre then the thing's place turned. The world keeps
all its bounds itself: as it refiles, one native pass,
`(collide-turns ...)` of `lib/physics/lisp.vp`, turns each held body, its
turn the thing's after its fit, `(quat-mul)`'s sums, its box square to the
world, `(collide-extent)`'s, and its centre, written in place and to the
flat arrays the pairs read, the same doubles as the Lisp gives,
`physics/test_held`. Space's 450 rocks held as turned boxes take 9µs a
refile on an M4.

A part of an owner, `(:attach)`, may have a turn of its own, `fit`, its
last: `(:move_owner)` turns it after the owner's, its offset turned by the
owner's turn. `(collide-after turn fit)` is the one after the other.

## Physics

`lib/physics/world.inc`, `Physics`, is an author's world of things over a
Mover and a Collide: kinds, handlers of two kinds, senses, a static world
in groups, and a step whose sweep gathers, keeps and bounces by itself.
`docs/lisp/physics.md`.

For it the sweep takes more than the bodies. `(. world :routes ...)` gives
it each body's kind and where a pair of two kinds goes: listed, gathered
straight into a nums with no list made of it, or, a pair of a sensor that
nothing is told of, let go of. `(. world :bounces block movers)` gives it a
Mover's own, and two that meet with nowhere else to go are bounced there,
by the Mover's hit.

## Touches

`lib/physics/touch.inc` has what a body is touching, for the sound of a
bump, the one rule of the demos: a sound is made only as a new thing comes
in to what it touches, never as one goes, nor as it comes to touch nothing.

	(defq touches (Touches [hold turn]))
	(. touches :update now keys [ways]) -> (key ...)

Each thing is a key of the app's own, a body's number or a symbol, and
`:update` is given those touched now and gives back those come in. A thing
is let go of once it has gone untouched for its hold, 0.3 seconds if not
said, so a graze, touching and shoved out frame by frame, is one touch;
one let go of and touched again comes in again. A surface that is one thing
all over, as Water's sand and rock, may be given the way it faces, `ways`
beside `keys`, `:nil` for one with none: it comes in again as it faces
round from where it did when it last came in, by more than `turn`, a
cosine, 0.7 if not said, so a slide along the sand into a rock is heard.
`physics/test_touch` holds it to the rule.

## Exact Shapes

A body's bound holds all of its shape. Where the bound is not near enough,
the app gives the body a narrow test, a plugin, `(. world :narrow id fn
[shape])`, `(fn world a b) -> :t | :nil`, and what it keeps for it, read
back by `(. world :shape id)`. Only pairs whose bounds meet are asked, and
the test says only yes or no: the depth and way are the bounds'. How exact
and how fast is the app's choice for its own shapes.

## Tasks and Speed

The library knows nothing of tasks, and its bodies are data. The work that
is heavy is in a few places, and they are VP natives: the grid, the sweep,
the meeting of two bounds, the box a bound is in, and a look's candidates
and its tests. A ray's own test is Lisp, of the few the grid gives it.

On an M4, a sweep of 500 bodies drifting in a world of their size takes 20
microseconds, of 2,000 90, of 8,000 433 and of 32,000 2.2ms: it grows as
the bodies do. Tested each against every other, as it was before the
grid, 8,000 took 277ms. A look of a ball of 40 takes under a microsecond
at any of those sizes.
