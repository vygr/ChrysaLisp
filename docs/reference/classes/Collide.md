# Collide

```image
docs/reference/classes/Collide.cwb
```

```code
(Collide cell [wrap]) -> collide

a world with a grid of cells so big, round so far each way if it wraps
```

### :aabb

```code
(. collide :aabb id) -> (lo hi)

the box square to the world a body is in, its least and most corners
```

### :aabb_owner

```code
(. collide :aabb_owner owner) -> :nil | (lo hi)

the box square to the world all an owner's bodies are in
```

### :add

```code
(. collide :add centre bound type [sensor turn mask]) -> id

a body, its centre, its bound, (:sphere r) or (:box hx hy hz), its
type; is it a sensor, a box's turn, a quaternion, square to the
world if not said, and its mask, the types it meets, all if not
said, -1. The centre is held, not copied: an app may move it in
place, then (:refile)
```

### :add_shape

```code
(. collide :add_shape owner place shape :type t [:scale s :spin spin :turn q :mask m :sensor :t :still :t]) -> id

a thing of a shape, (:bake), its body an owner's, at its place,
held: its bound the shape's, scaled by :scale, 1 if not said; turned
as :spin is, a Mover's spin held, (:hold), a box or a bound off the
thing's middle, or by :turn, still, or not at all; its :type, its
:mask, all if not said, is it a :sensor, as (:add), and is it :still,
never moving of itself, so never due in the sweep, what it meets
leading the pair, and two still ones never meeting. The world
keeps its bound and its box square to the world from then on. A
shape may be a bound alone, (:sphere r) or (:box hx hy hz), about
the thing's place, not turned in it
```

### :apart

```code
(. collide :apart a b) -> doubles

the way from one place to another, the shortest round the world
```

### :attach

```code
(. collide :attach owner centre offset bound type [sensor turn fit mask]) -> id

a body of an owner, the app's, whose centre is centre and turn turn,
so far from it, turned with it; moved with it, (:move_owner), never
meeting its others; a box of a turn of its own in the owner, fit, as
(bound-bake) gives, after the owner's. Of no offset, :nil, its centre
is the owner's, held as it is
```

### :bake

```code
(. collide :bake verts [stride]) -> shape

the shape of a mesh, its bound baked the once, (bound-bake), to give
each thing of it, (:add_shape); stride the numbers of a vertex, its
x y z first, 3 if not said
```

### :big?

```code
(. collide :big? id) -> :t | :nil

does a body reach more than half a cell: a big one leads a pair
with a small one tested as often, by its rank
```

### :bodies

```code
(. collide :bodies owner) -> (id ...)
```

### :bounces

```code
(. collide :bounces block movers) -> collide

a world of kinds with a Mover, lib/physics/world.inc, has the sweep
itself bounce and shove apart each two that meet of +route_none,
no handler nor gather of their kinds, neither a sense: the Mover's
hit, (. mover :hit), in VP, no list made of them nor any Lisp run.
block the Mover's own, (. mover :block), movers a nums, each body's
body of the Mover, as many as the bodies at the least. A narrow test
is not asked of them
```

### :bound

```code
(. collide :bound id) -> :nil | bound
```

### :boxes

```code
(. collide :boxes places rules ground) -> collide

and has it kick apart at their corners each two that meet of a route
of boxes, (. physics :boxes), the Mover's (:boxes), in VP: places the
Mover's, a list; rules a doubles, a +box_rule each; ground a nums of
one, the Mover's body that stands for what is fixed. A route of one
is from +route_boxes down, which rule and is it the other way round
```

### :cast

```code
(. collide :cast from way far [r mask skip]) -> :nil | (id t)

what a ball of r, 0 if not said, going a way of length 1 from a place
meets first, no further than far, and how far along: a ray, or a
thing of a size swept along it, of those of a type mask has, all if
not said, -1. Sensors it passes through, and the bodies of skip, a
list of their numbers, (:bodies), if said: the one that casts, from
inside itself, or one a shot has gone through. In pieces of the way, the
nearest first, each +collide_cast_cells long: the broad phase gives
those in the cells of the grid a box round the piece covers,
collide-look, and their bounds are met in VP, collide-cast; done at
the first piece the best yet is met in, as what is met nearer is
in a piece before it
```

### :centre

```code
(. collide :centre id) -> :nil | doubles
```

### :detach

```code
(. collide :detach owner) -> collide

all the bodies of an owner gone
```

### :every

```code
(. collide :every id n) -> collide

a body tested every n calls of :pairs, 1 each call
```

### :every_new

```code
(. collide :every_new n) -> collide

bodies added from now tested every n calls
```

### :exact?

```code
(. collide :exact? a b [caller]) -> :t | :nil

do two bodies whose bounds meet really touch: the first's narrow test
says, else the second's, else yes. A test is run in the env of who
asked, (callback), so it sees its own names, not these
```

### :hold

```code
(. collide :hold id src [fit offset]) -> collide

a body turned as the thing it follows is, src a doubles whose last
four are its quaternion, held as it is, as a Mover's spin is: what
turns it turns the body, the world keeping its box square to the
world as it refiles; fit a turn of its own after it, as
(bound-bake) gives; and offset, of a bound whose middle is not the
thing's, where it is in the thing, its centre then the thing's place,
held, and that turned as the thing is. One still is turned once
here, and again as it wakes, (:still)
```

### :holds?

```code
(. collide :holds? region p id [turn]) -> :t | :nil

is a body all in a region, a bound at a place turned by turn, not
only met by it
```

### :keep

```code
(. collide :keep id) -> nums

what a sense has in it kept from now, a volume whose contents are
always to hand: the nums given holds the bodies in it, their things
in a world of kinds, lib/physics/world.inc, as of the last call of
(:pairs) it was due, (:every); the sweep itself empties and fills
it, in VP, whatever else is done with its pairs. The same nums if
asked again; a sense gone, its nums is left as it was
```

### :mask

```code
(. collide :mask id mask) -> collide

a body of another mask from now, the types it meets
```

### :move

```code
(. collide :move id centre) -> collide

a body moved, its centre now that one, held
```

### :move_owner

```code
(. collide :move_owner owner centre [turn]) -> collide

an owner moved, and turned if said, all its bodies with it, each at
its offset turned as the owner is, and each its fit after the owner's
```

### :narrow

```code
(. collide :narrow id fnc [shape]) -> collide

a body's narrow test, (fnc collide a b) -> :t | :nil, the app's own,
and what it keeps for it, its shape; :nil, the bound is the answer
```

### :near

```code
(. collide :near p r [mask]) -> ((id depth way) ...)

the bodies a ball of r at a place meets, :within
```

### :owner

```code
(. collide :owner id) -> :nil | owner
```

### :pairs

```code
(. collide :pairs [narrow_fn caller]) -> ((a b depth way stands) ...)

the bodies that touch, of the pairs whose leader is due this call,
by their ranks, each pair once, a the less, how deep, the way from a to b,
and how many calls its test stands for, its leader's :every; of
those that may meet: each of a type the other's mask has, a sense's
alone, not of one owner, not both sensors. The grid of the broad phase made of
the bodies as they are, collide-file; then each body due, the bodies
in its own cells of the grid and the wide ones, those it leads whose
boxes square to the world meet its, then their bounds, all in VP,
collide-pairs; then their narrow tests, (:exact?), and (narrow_fn
collide a b depth way) -> :nil | (depth way), of all pairs, if
given, both run in the env of who asked. The next call after
```

### :reach

```code
(. collide :reach id) -> double

how far from its centre a body's bound reaches at most, however
turned, kept as it is shaped, (collide-reach) of its bound
```

### :refile

```code
(. collide :refile) -> collide

after bodies were moved in place: each body held and awake turned
as what it follows is now, (:hold) (:still), and the grid old,
(:stale)
```

### :reflat

```code
(. collide :reflat id) -> collide

a body's centre and half sizes for the native sweep as they are now,
one gone no box meets
```

### :remove

```code
(. collide :remove id) -> collide
```

### :reshape

```code
(. collide :reshape id bound) -> collide
```

### :routes

```code
(. collide :routes kinds nk routes gathers things) -> collide

a world of kinds, lib/physics/world.inc, has some pairs gathered,
not listed, by the sweep itself: kinds a nums, each body's kind, of
nk kinds, 0 for none; routes nk by nk, by the kinds of a pair's
lesser and greater body, a +route, lib/physics/consts.inc:
+route_none one that (:pairs) lists, or lets go of if it is of a
sense, +route_told one it lists that has a handler, else from
+route_gather on, which nums of gathers and is it the other way
round; to that nums go three numbers a pair, the things of the two,
of things, each body's, and how many calls the pair stands for. No
list is made of one gathered, nor is its narrow test asked. The
kinds and things at the least as many as the bodies
```

### :sensor?

```code
(. collide :sensor? id) -> :t | :nil
```

### :shape

```code
(. collide :shape id) -> :nil | shape
```

### :stale

```code
(. collide :stale) -> collide

bodies were moved in place: the grid of the broad phase is old, and
is made again before the next look. The sweep makes it every time
```

### :still

```code
(. collide :still id still) -> collide

a body still from now, :t, asleep, or not, :nil, woken, where it
is: its rank so, (collide-rank), each grid passing over one it no
longer holds. One gone to sleep is looked at by every body due
with the wide ones of the still grid, till there are too many, then
that grid is made again; one woken a look takes as fresh, and is in
the grid as the next sweep makes it again
```

### :turn

```code
(. collide :turn id turn) -> collide

a body turned, a quaternion, or square to the world, :nil
```

### :turn_held

```code
(. collide :turn_held ids) -> collide

the bodies held of those numbers turned as what they follow is now
```

### :turned

```code
(. collide :turned id) -> :nil | quaternion
```

### :view

```code
(. collide :view eye sides far [mask sensors things p half]) -> nums

the bodies an eye sees any of, each as far as it reaches, a ball its
reach, a box to its corner: no further than far, if over 0, and not
out past any of the sides, as (frustum-sides) gives them, or a doubles,
three numbers each, the way in
of a plane through the eye, of length 1; of those of a type mask
has, all if not said, -1, and not sensors unless asked. Each
body's number, or its thing's, of things, a nums, if given; the same
nums each time, and where each is from the eye and how far, four
numbers, (:ways). All in VP: the broad phase gives those in the cells of the
grid a box round all that is no further than far covers, or the box
given, p its middle and half its half sizes, of a view that is less
of it, collide-look; then each against the view, collide-view
```

### :ways

```code
(. collide :ways) -> doubles

of the last (:view), where each body it saw is from the eye, round
the world, and how far, four numbers each, in their order: the
offset, x y z, not of length 1, then its length
```

### :within

```code
(. collide :within region p [mask sensors turn]) -> ((id depth way) ...)

the bodies a region meets, a bound at a place turned by turn, of
those of a type mask has, all if not said, -1, and not
sensors unless asked: each how deep, and the way from the place to
it. What a buoy has near it, what a blast reaches. All in VP: the
broad phase gives the few that may, collide-look, those in the cells
of the grid the region's box covers; then the boxes square to the
world and the bounds, collide-within
```

