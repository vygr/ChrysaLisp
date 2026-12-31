# Physics

```image
docs/reference/classes/Physics.cwb
```

```code
(Physics wrap cell [every roam]) -> physics

a world round so far each way, a vec3, 0 a way it does not, of cells
of a grid so big; its things met every so many steps, 1 if not said,
a part of them a step, and filed in the grid again as often, for a
world of many slow things; roam, its things go on past the box and are
not brought back into it, only met round it, an endless world whose
chunks come round again
```

### :aabb

```code
(. physics :aabb thing) -> (lo hi)

its body's, or of a thing of none all its parts'
```

### :add

```code
(. physics :add kind place shape :type t [:mask m :every n :scale s :vel v :tumble :t :spin spin :shove d :turn q :follow q :mass m :info x ...]) -> thing

a thing of a kind, the author's, at its place, held, of a shape,
(:bake), or a bound alone, (:sphere r) or (:box hx hy hz), or of
none, :nil, one that only moves, and meets nothing:
:scale its size, 1 if not said; :vel its velocity; :tumble :t to
turn as it spins, the world following it, or :spin its tumble, the
author's own to share, as :vel and :shove may be; or :follow a
quaternion of the author's it is turned as, held, turned in place by
the author; else :turn still, or not turned; :type what it is, the
author's bits, always said, and :mask the types it meets, all if not
said, -1, never 0, as the Collide has them; :every how many steps
between its tests, the world's if not said, 1 a thing met every
step in a world of slow things met a part a step, a player: the
one of two tested more often is the one whose being due tests
them, (. collide :every); :info what the author
has it carry, (:info); and any of the
Mover's numbers, :mass :drag :bounce :grind :grip :gyre and the rest,
(. mover :set). Its number, the Mover's body's
```

### :asleep?

```code
(. physics :asleep? thing) -> :t | :nil
```

### :bake

```code
(. physics :bake verts [stride]) -> shape

the shape of a mesh, its bound, (bound-bake), to give the things of
it; a mesh made by a child of a farm is baked there, (bake-mesh)
```

### :body

```code
(. physics :body thing) -> id

its body in the Collide
```

### :bound

```code
(. physics :bound thing) -> bound
```

### :boxes

```code
(. physics :boxes kind_a kind_b bounce grind [lean bias most]) -> physics

each two of two kinds that meet, boxes, a pile's, a wall's and what
hits it, kicked apart at their corners and shoved out by the sweep
itself, the Mover's (:boxes), no handler run: kind_b may be fixed,
kind_a not. And if lean is said, two whose way apart leans more from
up and down than that, its up or down less than lean, that close
more up and down than across, and are in each other up and down
less than bias times as far as that way, are parted up and down, the
one higher up, no deeper than most: so one that lands on another is
held up by it, not pushed out across it and slid down past. A ball
has the Mover's hit. Done as the sweep finds them, before any handler
of other kinds is told
```

### :cast

```code
(. physics :cast from way far [r mask skip]) -> :nil | (thing t)

skip, if said, not met: a thing that moves, its body and its parts,
or a list of things that are fixed, each its own body's number
```

### :collide

### :fix

```code
(. physics :fix group kind place shape :type t [:mask m :scale s :turn q :spin spin :still :nil :of thing]) -> id

a thing that never moves, of the world's static environment, a
stone, a wall: a body, no more, of a kind, at its place, of a shape
as (:add) takes, :scale so big, :turn turned, of a :type and a :mask
as (:add) has them; or turned as the last four of :spin are, a
doubles held, as its place is, so walls that are of one thing the
author moves go as it does, each where its shape's middle is in it,
told so by :still :nil, or by (. collide :still) from when it does,
the author's to change in place before a step; and of a
:of a thing, one with no body of its own the author moves, a ship its
hull's walls are, what meets it, by (:boxes) or the Mover's hit,
knocks that thing by its mass, about its middle, by its :gyre, not
nothing at all, the author's to look at after a step; and of a
group, the author's key, a chunk of an environment made as it is
wanted and let go of together, (:unfix). Fixed things never meet
each other. A thing that meets one, with no handler of their kinds,
is bounced and shoved off it, all of the way. Its number, its body's
in the Collide, what a handler is given for it, and what (. collide
:near) and :cast say of it
```

### :flock

```code
(. physics :flock thing kept near) -> :nil | (n middle velocity push)

what a flock steers by, of the things kept, (:keep), of a sense of
thing's whose mask senses only things that move: how many, thing
itself not one of them, the middle of them, their mean velocity,
and the push away from those nearer than near, each the more the
nearer, near at a touch. :nil with none. A boid turns to the mean
velocity, toward the middle, and along the push, by weights its
own. All of it in VP, (move-flock)
```

### :follow

```code
(. physics :follow thing q) -> physics

a thing turned as a quaternion of the author's is from now, held
```

### :gather

```code
(. physics :gather kind_a kind_b) -> nums

the pairs of two kinds that meet not told one at a time, (:on), but
gathered: each (:meet) the nums given here holds them, three numbers
a pair, a of kind_a, b of kind_b, and how many steps the test stands
for, for the author to act on together after it, by a native of the
library's, (. mover :attract), or its own. Nothing bounced. The sweep
itself puts them there, in VP, no list made of a pair nor any Lisp
run for it, (. collide :routes)
```

### :ground

```code
(. physics :ground key val ...) -> physics

the numbers of what never moves, (:fix), all that is not :of a thing
alike, as (. mover :set) has them: two that meet bounce by the less
of their bounce, so for a wall to give more back than the Mover's
little, both are to be told
```

### :info

```code
(. physics :info thing [info]) -> info

what the author has a thing carry, anything, :nil if nothing: given
as it is made, (:add) :info, or here, from now. A thing need not be
an object: one of no shape with a sense round it is a place that
knows what is near it, (:sense) (:keep), a cluster's middle, a
station, and this what it is to the author
```

### :keep

```code
(. physics :keep sense) -> nums

what a sense has in it kept from now, a volume whose contents are
always to hand: the nums given holds the things in it, a fixed thing
its own number, as of the last step the sense looked, its every;
the sweep itself empties and fills it, in VP, no handler run, though
its pairs are told or gathered too if their kinds have one. The
same nums if asked again
```

### :kind

```code
(. physics :kind thing) -> kind
```

### :mask

```code
(. physics :mask thing mask) -> physics

a thing that meets the types of another mask from now, all of its
bodies: what comes apart from inside another, till it is clear
```

### :meet

```code
(. physics :meet [caller]) -> physics

each two that meet this step handed to the handler of their kinds,
or gathered, (:gather), or bounced and shoved apart, the Mover's hit,
if neither, off a fixed thing all of the way, the ground a body of
the Mover's nothing moves; what a sense has in it only told, or
gathered, or kept, (:keep). The sweep itself gathers, keeps and
bounces, in VP, (. collide :routes) (:keep) (:bounces): only what a
handler is to be told comes back to be told here. Nothing to meet,
with no thing that moves of a body or a sense: the fixed never meet
each other. A handler is run in the env of who asked, caller, the
caller's if not said, (callback), so it sees its own, not these.
The other tasks of the node given a turn between pairs,
(task-slice): a heap of thousands meeting is many each step
```

### :met

```code
(. physics :met) -> nums

asked by a handler, (:on), as it is told: the two bodies of the
Collide that met, its first thing's first, a thing's own, a
sense's, or a part's, (:part), to tell which part of a thing it
was, and where it is, (. collide :centre), and how far it
reaches, (. collide :reach). The same nums each time
```

### :move

```code
(. physics :move dt [caller]) -> physics

all moved on by dt, and the world's bounds kept as they move and
turn, turned again every so many steps as the world was made, if any
thing that moves has a body or a sense. The Mover's :flow_fn is run in
the env of who asked
```

### :mover

### :near

```code
(. physics :near p r [mask]) -> ((thing depth way) ...)

the things a ball meets, each by its number, a fixed thing the number
(:fix) gave: a look that may meet both kinds of thing is told which
by its mask
```

### :on

```code
(. physics :on kind_a kind_b fnc) -> physics

what a thing of kind_a and one of kind_b do as they meet,
(fnc a b way depth stands), a of kind_a, way from a to b, how deep,
and how many steps the test stands for, the author's kicks and
shoves; :nil the Mover's hit, a bounce and a shove apart, as for two
kinds with no handler. A kind may be a sense's
```

### :part

```code
(. physics :part thing bound [turn offset]) -> part

one more body of a thing, a bound, (:sphere r) or (:box hx hy hz),
turned if said, that the author places, (:part_at): a thing of
several shapes that move within it, a craft's hull and its rings,
each where its own matrix has it, the thing itself of no shape,
:nil, or of one. Of the thing's kind, type, mask and every: what
meets a part meets the thing, the handler of its kind told, and
which part it was is (:met), for a hit off the thing's middle to
turn it; its parts never meet each other. At the thing's place
till it is placed. Or, offset said, a vec3 in the thing's own frame,
it is there on it for good, moved and turned as the thing is, by the
world, each step, nothing to place: a thing of several boxes, an L of
two. Two such of kinds that are boxes, (:boxes), are kicked and turned
about their things' middles, not their own, as hard to turn as a
thing's :gyre says, if it has one. Its body's number, to
place it by and (:unpart)
```

### :part_at

```code
(. physics :part_at part centre [turn bound]) -> physics

a part where it is now, its middle, held, and its turn, a
quaternion, if it has one, and of another bound, if said: placed
by the author each step it moves, as its matrix has it
```

### :reach

```code
(. physics :reach thing) -> double

how far a thing's bound reaches round its middle at most, however
it is turned: what a handler gives the Mover's hit of each
```

### :remove

```code
(. physics :remove thing) -> physics

its body, its parts and its senses no longer of those that are swept
```

### :scale

```code
(. physics :scale thing scale) -> physics

a thing so big from now, its shape as it was: its bound made so in
place, a shape about the thing's middle, else its body made again
```

### :sense

```code
(. physics :sense thing kind reach [mask every]) -> id

a sense round a thing, a ball as far as reach, of a kind of its own:
what is in it is told to the handler of its kind and the other's,
(:on), the thing first, nothing bounced; a pull, a field, a beam's
reach. Of the thing's type; mask the types it senses, all if not
said, -1; every, how many steps between its looks, the world's if
not said. Its body's number, to (:unsense) it by
```

### :senses

```code
(. physics :senses thing) -> (id ...)

the senses round a thing
```

### :shape

```code
(. physics :shape thing shape [scale]) -> physics

a thing of another shape from now, its mesh come, or as big as scale,
as it was if not said; its body made again of it, what it senses
kept; or of none, :nil, its parts, (:part), all there is of it
```

### :sleep

```code
(. physics :sleep thing) -> physics

a thing asleep, where it is, at rest: not moved, as heavy as can be
to what meets it, its bodies still, (. collide :still), so never
due nor filed again each step, met only by what moves, and two
asleep never meeting: a building's parts till they are wanted, the
rubble that has come to rest. Woken by (:wake)
```

### :step

```code
(. physics :step dt) -> physics

all moved on by dt, (:move), and each two things that meet handed to
the handler of their kinds, (:meet), in the caller's env
```

### :unfix

```code
(. physics :unfix group) -> physics

all the fixed things of a group gone, a chunk let go of
```

### :unpart

```code
(. physics :unpart part) -> physics

a part let go of, its body's number as (:part) gave it
```

### :unsense

```code
(. physics :unsense sense) -> physics

a sense let go of, its body's number as (:sense) gave it
```

### :view

```code
(. physics :view eye sides far [mask sensors p half]) -> nums

the things an eye sees any of, no further than far and not out past
any of the sides, (. collide :view): each thing's number, a fixed
thing its own, a thing of several bodies once for each seen; the
same nums each time, and where each is from the eye, (:ways)
```

### :wake

```code
(. physics :wake thing) -> physics

a thing asleep, (:sleep), woken where it is, at rest, moved and met
from the next step as before it slept
```

### :ways

```code
(. physics :ways) -> doubles

of the last (:view), where each thing it saw is from the eye and how
far, four numbers each, in their order: the offset, x y z in the
world's units, not of length 1, then its length
```

### :within

```code
(. physics :within region p [mask sensors turn]) -> ((thing depth way) ...)
```

