# Physics

`lib/physics/world.inc`, `Physics`, is a world of things for an app to
author. An app with things in it, that move and meet, uses this, and needs
no glue of its own.

It has no units of its own: places, sizes, speeds and what it gives back
are in whatever units the app puts its world in.

It is not a solver. What two things do as they meet is the author's: a
handler of their two kinds, which answers with kicks and shoves. Two kinds
with no handler are bounced and shoved apart. The library does what is
heavy and the same in every app, in VP, and the app scripts what happens.

```vdu
(import "lib/physics/world.inc")
(bits +type 0 (bit rock ship))
(defq world (Physics (doubles 1000d 1000d 1000d) 62.5d))
(defq rock_shape (. world :bake verts 7))
(defq rock (. world :add :rock place rock_shape :type +type_rock :scale 3d :vel vel :tumble :t :mass 27d))
(. world :on :rock :ship (lambda (rock ship way depth stands) ...))
(. world :step dt)
```

A world is two utilities, each of use on its own:

| | Library | What it does |
|---|---|---|
| a Mover | `lib/physics/move.inc`, `docs/lisp/move.md` | where each thing is and how it moves |
| a Collide | `lib/physics/collide.inc`, `docs/lisp/collide.md` | what each thing meets |

and two beside them, `lib/physics/bake.inc`, the shapes of meshes, and
`lib/physics/touch.inc`, what a thing has come to touch.

```image
docs/diagrams/physics_layers.cwb
```

## The World

*	`(Physics wrap cell [every roam])`, a world that goes round so far each
	way, a vec3, 0 a way it does not wrap, in a grid of cells so big.
	`every`, a thing is met every so many steps, a part of them each step,
	1 if not said: for a world of many slow things. `roam`, its things go
	on past the box, not brought back into it, and are met round it: an
	endless world whose chunks come round again.

*	`(. world :mover)` and `(. world :collide)`, the two under it, for what
	it has no method of its own for.

A cell is best about twice the size of most things: a thing is filed in
every cell its box covers, and is met only with those in its own cells.

## Types and Masks

Every body has a type, the app's bits of what it is, named once by
`(bits +type 0 (bit rock buoy ...))` so no two share a bit, and a mask,
the types it meets, their `(bit-mask)`, all of them if not said, -1. Two
things meet if each is of a type the other's mask has. A sense meets what
its mask has and is met by nothing. A look, `:near` `:within` `:view`
`:cast`, finds the things of the types its mask has, all if not said. A
type or a mask is never none or 0: it is refused, named. A thing nothing
should meet still has a type, one no mask has: it is seen, not bumped.

## Things

*	`(. world :add kind place shape [key val ...]) -> thing`, a thing of a
	kind, a symbol of the author's, at its place, a doubles the world moves.
	Its number is its body's in the Mover.

*	`(. world :remove thing)`.

A shape is what `(. world :bake verts [stride])` makes of a mesh, or a
bound alone, `(:sphere r)` or `(:box hx hy hz)`, or `:nil`: a thing of no
shape only moves, and meets nothing.

| Key | What it is |
|---|---|
| `:scale` | its size, 1 if not said |
| `:vel` | its velocity, a doubles the author may share, or new |
| `:tumble` | `:t` to spin, its bound turning with it |
| `:spin` | its spin, a doubles the author may share |
| `:shove` | what it still has to be moved by, a doubles the author may share |
| `:turn` | turned so and still |
| `:follow` | a quaternion of the author's it is turned as |
| `:type` | what it is, its bits, always said |
| `:mask` | the types it meets, -1 all if not said |
| `:every` | how many steps between its tests, the world's if not said |
| `:info` | anything the author has it carry |
| the rest | the Mover's numbers, `:mass` `:drag` `:bounce` and so on |

A player in a world of many slow things, one made with an `every` of 12
say, is a thing of `:every 1`: it is met every step with what it touches,
each test standing for 1, as of two things the one tested more often is
the one whose being due tests them. So a player is kept out of the
world's things by the world's own sweep, a thing of a shape and a kind as
any other, its handler told of each it touches, and no look round it is
made each frame beside the sweep.

*	`(. world :shape thing shape [scale])`, a new shape, as its mesh comes.

*	`(. world :part thing bound [turn offset]) -> part`, one more body of a thing,
	a bound the author places: a thing of several shapes that move within
	it, a craft's hull and its rings, each where its own matrix has it. The
	thing may be of no shape itself, `:nil`. A part is of the thing's kind,
	type, mask and every: what meets it meets the thing, and its parts
	never meet each other. `(. world :part_at part centre [turn bound])`
	places it, each step it moves; `(. world :unpart part)` lets it go,
	and `(:remove)` of the thing takes its parts with it. With an offset, a
	vec3 in the thing's own frame, the part is fixed to it there, moved and
	turned as the thing is, by the world: a thing that is one box badly and
	two well, an L. Of kinds that are `(:boxes)`, a part that is hit off the
	thing's middle turns it about that.

*	`(. world :scale thing scale)`, a new size, made in place.

*	`(. world :mask thing mask)`, meets the types of another mask from now,
	as what comes apart from inside another does till it is clear of it.

*	`(. world :follow thing q)`, turned as `q` is from now.

*	`(. world :info thing [info])`, what it carries, set or read.

*	`(. world :kind thing)` `(. world :body thing)` `(. world :bound thing)`
	`(. world :aabb thing)`, and `(. world :reach thing)`, how far its
	bound reaches round its middle at most, kept as it is shaped: what a
	handler gives the Mover's hit of each of its two.

## Meeting

*	`(. world :on kind_a kind_b fnc)`, what two kinds do as they meet,
	`(fnc a b way depth stands)`: `a` of the first kind, `way` from a to b,
	of length 1, `depth` how far one is in the other, and `stands` how many
	steps the test stands for. `:nil` for `fnc` is the bounce.

*	`(. world :met) -> nums`, asked by a handler as it is told: the two
	bodies of the Collide that met, its first thing's first. For a thing
	of parts it says which part, where that is, `(. collide :centre
	part)`, and how far it reaches, `(. collide :reach part)`: a hit off
	the thing's middle, the arm of it given to `(. mover :hit)`, turns it.

*	`(. world :gather kind_a kind_b) -> nums`, the pairs of two kinds not
	told one at a time but gathered, for what is done to all of them
	together: after each step the nums holds them, three numbers a pair, a,
	b and how many steps. A pull is done to them all in one call, `(.
	mover :attract)`.

*	`(. world :boxes kind_a kind_b bounce grind [lean bias most])`, two
	kinds of boxes the sweep kicks apart itself as it finds them, the
	Mover's `(:boxes)` with no handler run, so a heap of broken parts costs
	no Lisp a pair; `kind_b` may be fixed. Given `lean`, two whose way
	apart leans further from up and down than that, that close more up and
	down than across and are in each other up and down less than `bias`
	times as deep, are parted up or down, no deeper than `most`: one that
	lands on another is held up by it, not pushed out and slid down past.
	One in several at once is put out of each: every meeting adds to what a
	thing still has to be moved by only what the others have not given it
	along that way, so two the same way are no more than the deeper. What
	is still owed from the step before counts, as it eases in.
	One given a `:settle`, a speed, `(. mover :set id :settle speed)`, is
	put up out of a fixed box as any is, but while slower than that no
	higher out of others that are loose, so a heap does not swell as its
	pieces, that came to rest in each other, are put apart.
	They are done before any handler of other kinds is told.

*	A thing's exact shape is a narrow test on its body, `(. (. world
	:collide) :narrow (. world :body thing) fnc shape)`, `(fnc collide a b)
	-> :t | :nil`, the shape kept for it, `(. collide :shape body)`. It is
	asked only of a pair whose bounds meet and whose kinds have a handler:
	a pair the sweep bounces itself is never asked. Its depth and way are
	still the bounds', so a handler of shapes much smaller than their
	bounds bounces by the way and shoves by little or nothing.

## Senses

A sense is a ball round a thing that says what is in it and pushes
nothing: a pull, a field, a beam's reach, a zone.

*	`(. world :sense thing kind reach [mask every]) -> sense`, a sense of a
	kind of its own, so a handler or a gather of that kind and another is
	told what is in it, of the types `mask` has, all if not said. `every`,
	how many steps between its looks.

*	`(. world :unsense sense)`, a sense let go of.

*	`(. world :keep sense) -> nums`, what is in it kept: after each look the
	nums holds the things in it, with no handler run.

*	`(. world :senses thing)`, the senses round a thing.

A thing of no shape, with a sense kept and its `:info`, is a place that
knows what is near it: the middle of a cluster, a station, a trigger.

## A Static World

*	`(. world :fix group kind place shape :type t [:mask m :scale s :turn
	q]) -> id`, a thing that never moves, a stone, a wall, of a group, a key of the
	author's.

*	`(. world :unfix group)`, all of a group gone.

*	`(. world :ground :bounce b)`, the numbers of all that is fixed, as
	`(. mover :set)` has them. Two that meet bounce by the less of their
	bounce, and a fixed thing has little, 0.1, so for a wall to throw back
	what comes to it both are to be told.

A wall may be of one thing the author moves: with `:spin spin` it is turned
as the last four of that doubles are, and its shape's middle, `(mid turn
bound)`, is where it is in the thing, at `place`. Both are held, so all the
walls of a thing share the two and go as they are changed in place, told they
move by `:still :nil`, or `(. (. world :collide) :still id :nil)`.

And `:of thing`, a thing of the world with no body of its own, a ship its
walls are of: what meets them by `(:boxes)`, or the Mover's hit, knocks that,
by its `:mass`, about its place, as hard to turn as its `:gyre` says. The
author places it before a step and sees after how it goes.

A chunk of a world, made as it is wanted, is a group, fixed as its mesh
comes and let go of together. Fixed things never meet each other. What
meets one is bounced off it, all of the way, or told to the handler of
their kinds.

A fixed thing is still: it is never due, so it never looks for what it
meets, and what moves finds it. The still are in a grid of their own,
filed only as more of them are made or moved than go with its wide ones,
64, so a step costs what moves, not how big the world is, and a wreck that
opens into dozens and looks about each does not file them all for each.

## Asleep

*	`(. world :sleep thing)`, a thing asleep where it is, at rest.

*	`(. world :wake thing)`, woken, moved and met from the next step.

*	`(. world :asleep? thing) -> :t | :nil`

A thing asleep is still as a fixed one is: not moved, as heavy as can be
to what meets it, and two asleep never meet. What moves meets it, and
looks find it. It is a part of a building till it is wanted, or rubble
that has come to rest, woken as a blast reaches it. One gone to sleep is
looked at by every thing due till enough have, then the grid of the still
is filed again; one woken is passed over there and looked at as one just
moved is, till the next step files what moves, so a few a step cost little.

## Looking

An app asks the world what is near, what is in a blast, what the frame
sees. It never scans its own list of things.

*	`(. world :near place r [mask])` and `(. world :within region place
	[mask sensors turn])`, the things a ball or a region meets, each
	`(thing depth way)`. A fixed thing is said by the number `:fix` gave,
	here as to a handler, by `:view` and by `:keep`: a look that may meet
	both kinds of thing tells them apart by its mask.

*	`(. world :cast from way far [r mask skip]) -> (thing t) | :nil`, what a
	ray, or a ball swept along it, meets first, and never `skip`, if said:
	a thing that moves, its body and its parts, or a list of fixed things,
	each the number `:fix` gave. The one that casts, from inside itself,
	or one a shot has gone through. It goes in pieces of the way,
	the nearest first, each four cells long: the grid gives the bodies in
	the cells round a piece, `collide-look`, they are met in VP,
	`collide-cast`, and it is done at the first piece its best is met in,
	so a long ray that soon meets a wall looks at the bodies near it only.
	Of two met as near, either may be said.

*	`(. world :view eye sides far [mask sensors]) -> nums`, the things an
	eye sees any of: no further than `far`, and not out past any of
	`sides`, three numbers a side, the way in of a plane through the eye.
	The same nums each time. `(. world :ways)` is where each is from the
	eye and how far, four numbers each: the offset, x y z in the world's
	units, not of length 1, then its length; divide by it for the way.

*	`(. world :flock thing kept near) -> (n middle velocity push) | :nil`,
	what a flock steers by, of the things kept by a sense of `thing`'s,
	`(:keep)`, its mask the types of things that move: how many, the middle
	of them, their mean velocity, and the push away from those nearer than
	`near`, each the more the nearer. A boid turns to the mean velocity,
	toward the middle and along the push, by weights of its own; flocks
	that come within a sense's reach of each other become one.

## The Step

`(. world :step dt)` is `(. world :move dt)`, every thing moved on and its
bounds with it, then `(. world :meet)`.

The meet is one sweep, in VP. It files the things in the grid as they
are, then for each thing due looks in its own cells, and deals itself with
what it finds: a pair gathered goes to its nums, what a sense keeps to its
nums, a pair with no handler is bounced. Only a pair with a handler comes
back to Lisp, to be told.

```image
docs/diagrams/physics_step.cwb
```

## Meshes Made by Children

A mesh made by a child of a farm is baked there, `lib/physics/bake.inc`:
`(bake-mesh verts stride [centred])` gives its shape as bytes to send back
with the mesh, and the app reads it with `(bake-of data) -> (shape
reach)`, and adds the thing, or gives it its shape, as the reply comes.

## Hulls

A thing of many solids, a station, a ship, has one bound that is mostly empty,
and a box round a drum has corners the drum has not. `lib/physics/hull.inc` has
such a thing met as it is drawn:

```vdu
(mesh-solids verts stride) -> (solid ...)
(Hull solids [deep]) -> hull
(Hulls) -> hulls
(. hulls :put hull model) -> id
(. hulls :place id model) -> hulls
(. hulls :drop id) -> hulls
(. hulls :meet from way) -> :nil | (t id)
(. hulls :near at r) -> :nil | (depth out id)
```

A `Hull` is made of a mesh's closed solids, `(mesh-solids)`, the once. Each has
its bound baked, in a nest of the hull's own, `docs/lisp/nest.md`, and the
planes of its faces kept. A solid with a hollow, a bent bar, is cut in halves till no hollow
left is deeper than `deep`, which is then filled. `Hulls` places them by the
matrix they are drawn by, many of the one hull if there are, and nothing of the
shape is given by hand.

*	`(:meet)` is where a line first meets one, 0 to 1 of its way: exact, so a
	shot that flies far in a frame passes through nothing, however thin. Some 1.1
	us among 110 hulls of 15 solids each, and 1.8 among 1,000.

*	`(:near)` is how far in `r` of one a place is, the one it is most in, and
	the way out, square to the face it is nearest.

What turns together is best a `Hulls` of its own, asked of the place turned
back, so nothing in it is ever moved.

## Things of Parts, Joints and Motors

A `Mover`'s bodies go each its own way and bounce. `Jointed`,
`lib/physics/jointed.inc`, is for what is made of parts held together: a robot,
a crane, a trailer, a door. It is a solver, a world of its own, and its parts
stand on what holds them up:

```vdu
(defq world (Jointed))
(. world :solids (list (list at half turn) ...))
(defq body (. world :part place half mass) leg (. world :part place half mass))
(defq hip (. world :hinge body leg at axis low high))
(. world :drive hip angle most)
(. world :step dt)
```

* A part is a box, half its sizes, of so many kilograms, 0 for one that never
  moves. A solid is a box with a turn, `:nil` if square to the world.

* A hinge holds two parts together at a place and lets them turn about an axis,
  from `low` to `high`. How they stand as it is made is its angle 0.

* A ball joint turns every way about its place, an ankle, a shoulder, a tow bar:
  `(. world :ball leg foot at axis across [lean twist])`. `axis` is the way that is
  straight as they are now, `across` one square to it, and it leans off straight
  no further than `lean`. It twists about its own length no further than `twist`
  either way, and with none said round and round: a foot longer than it is wide is
  to have one, or it comes to point backwards. Its angle is how far it leans.

* `(:drive)` has a motor bring a hinge to an angle, turning no harder than
  `most` newton metres. `:nil` lets go of it, and it is limp. A ball joint is
  told two angles, a doubles: how far its second part leans about `across`, and
  about the way ahead, `across` x `axis`; and a third, how far it is to twist, if it
  has a `twist`, 0 if not said.

* `(. world :roll hinge speed most)` has the motor of a hinge keep turning, so
  many radians a second, no harder than `most`: a wheel's. Told 0 it is a brake,
  and what it is on does not creep down a slope.

* A part of 0 kilograms goes just as `(. world :send part place turn vel spin)`
  says, and is moved by nothing: a lift, a door, or a thing that is in another
  world. What stands on it goes with it.

* `(. world :away part mass)` says that a part is of another world, where a thing
  of so many kilograms has it. It goes on as it was sent, falls for nothing and
  stands on nothing, but gives way to what meets it as all of that thing would. So
  two things, each in a world of its own, may meet, each sent the parts of the
  other every frame: a light one does not push a heavy one far.

* `(:kick part push [at])` hits a part. `(:place)` `(:turn)` `(:vel)` `(:spin)`
  are of a part, `(:angle)` `(:open)` of a hinge, the last how far apart its two
  places have come, which a load can make a hair or so.

* `(:under place most)` is how far straight under a place the first solid is and
  the way out of its face, `(far way)`, or `:nil`: to feel for the ground.

A step is cut into small ones, 960 a second. In each the parts go on alone, the
joints pull them together again and the solids push them out, each by moving
them, and how fast they go is how far they were moved. So it does not burst,
however it is pulled. A world has 48 parts, 48 joints and 96 shapes at most.

A part meets the world by its shapes, boxes, each with a grip of its own:

```vdu
(. world :shapes foot (list (list at half turn grip) ...))
```

* `at` and `turn` are in the part's own space, `:nil` for no turn, and for the
  world's grip. Till it is told, a part is the one box it was made as.

* They meet the solids and the shapes of other parts, but for two parts a joint
  holds together. So two robots of one world meet each other.

* They meet by faces, by edges and by corners, whichever is so: a plate lies on
  a wall thinner than it is wide, and a bar lies across a ridge.

* What stands does not creep. Each place that meets is kept from step to step,
  with where it took its grip, and is held there till it is pushed harder than
  it grips; then it slides. A floor of many boxes has no seams to trip on.

* `(. world :press part)` is how hard a part was pressed on in the last step,
  newtons: what a foot feels.

They are looked for from the whole down, the solids near the thing, near each
part and near each shape, four times in a sixtieth of a second, so what is not
near costs nothing. To step many worlds alike in one run, each has its own
`near` and `meets`, starting as 0 and kept from step to step.

The small steps are a kernel, `lib/physics/jointed.shader`, native on the CPU. An
index of it is one thing, so many can be stepped in one run, each on
its own, on the CPU or on the GPU, `grounds` saying which of the solids each is
among, the first of them and how many: a course of its own, or all of them. For a robot of 13 parts,
12 motors and 19 shapes on an M4, a frame of 60 a second:

| Stepped by | Microseconds a robot |
|---|---|
| `(:step)`, one robot of a battle of 24, all that is near it and its mind too | 270 |
| the kernel on one core, that robot | 190 |
| the kernel on the GPU, 4,096 in a run | 0.5 |

`lib/physics/jointed_gpu.inc` is that run on the GPU: `(crowd-make worlds many solids
dt steps [joints_least])`, a list of worlds, a kind of thing each, so not all of a crowd need be
alike, each thing's kind in `grounds`, one of `+crowd_kinds`, `(crowd-step crowd)` and
`(crowd-free crowd)`, its buffers `+crowd_buf`, for an app's own kernels to read and
write. There is no crowd, `:nil`, on a node with no GPU, or where the GPU's driver
does not build so big a kernel within a minute, as a Pi 4's does not. What is where in a row of them is in
`lib/physics/jointed_rows.inc`, for Lisp and for kernels, `+state_row` a part,
`+joint_row`, `+aim_row` and the rest.

Which to use is by how many there are, as an app wants the places back each
frame, and to wait for the GPU is over a millisecond however few it did:

| Robots | Native, a frame | The GPU, read back |
|---|---|---|
| 1 | 0.21 ms | 1.3 ms |
| 8 | 1.6 ms | 1.5 ms |
| 64 | 12.8 ms | 1.6 ms |

The same robots on the CPU and on the GPU are under half a millimetre apart
after half a second, 3 at the most, as a single is rounded a little differently
on each.

## Touches

`lib/physics/touch.inc`, `Touches`, is what a thing is touching, for the
sound of a bump: a sound only as something new comes to touch it, never as
one goes.

```vdu
(defq touches (Touches [hold turn]))
(. touches :update now keys [ways]) -> (key ...)
```

`keys` are what touch it now, a thing's number or a symbol, and those come
in are given back. One is let go of when it has gone untouched for `hold`,
0.3 seconds if not said, so a graze is one touch. A surface that is one
thing all over can be given the way it faces in `ways`: it comes in again
as it faces round by more than `turn`, a cosine, 0.7 if not said, so a
slide along a floor into a wall is heard.

## Speed

On an M4, the microseconds a frame:

| A world | Things | Microseconds |
|---|---|---|
| sparse and drifting, its sweep | 500 | 20 |
| | 2,000 | 90 |
| | 8,000 | 433 |
| | 32,000 | 2,200 |
| balls filling a fifth of it, bouncing, its meet | 500 | 90 |
| | 2,000 | 476 |
| | 8,000 | 2,134 |
| fixed parts, towers of walls and floors, with 1,000 thrown among them, its step | 8,000 | 370 |
| | 75,000 | 1,350 |
| the same parts asleep | 75,000 | 1,500 |
| and 20 woken and 20 put to sleep each step | 75,000 | 1,900 |

A look with a ball of 40 in the sparse worlds takes under a microsecond.

## In the Demos

These are worked examples of a world:

*	Flight, `docs/apps/flight.md`: craft that keep apart, by the bounce
	alone.

*	Space, `docs/apps/space.md`: rocks with a handler, pulls gathered,
	buoys that follow a turn, the ship a thing met every step, the
	visitor a thing of parts, and every look asked of the world.

*	Water, `docs/apps/water.md`: things of no shape, and a static world of
	stones in chunks, fixed and let go of together.

*	Armour, `docs/apps/armour.md`: a city that wraps, its tanks and walkers
	things that keep apart, the player's one as heavy as can be.

*	Fleet, `docs/apps/fleet.md`: squadrons of fighters, the player's among
	them, a thing moved by hand, `:kinematic`.

*	Robots, `docs/apps/robots.md`: a world of fixed boxes alone, only asked
	of, what is near a drone and what its way meets.

*	Voxel, `docs/apps/voxel.md`: shapes of many parts that fall, knock each
	other about and come to rest, on the same boxes and balls that are drawn.

*	Loom, `docs/apps/loom.md`: a level's walls and things fixed, each in a group
	of its own, so a door's are made again as it moves, and the player a ball
	that walks among them.

*	Motion's Physics film, `apps/media/motion/films/physics.mtn`: a world on a
	scene's stage, its things followed by figures, `docs/ai_digest/motion.md`,
	each beat a part of this page, a hit, shapes with their baked bounds
	and boxes, a narrow test of outlines, polygon to polygon, a handler, a
	sense and its pull, a sense kept, a ray cast, an eye's view, and walls
	fixed and let go of.

`tests/lib/physics/world` checks the class.
