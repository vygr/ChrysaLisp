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
```

### :add

```code
(. physics :add kind place shape [:scale s :drift v :tumble :t :spin spin :shove d :turn q :follow q :mass m :mask n :info x ...]) -> thing

a thing of a kind, the author's, at its place, held, of a shape,
(:bake), or a bound alone, (:sphere r) or (:box hx hy hz), or of
none, :nil, one that only moves, and meets nothing:
:scale its size, 1 if not said; :drift its velocity; :tumble :t to
turn as it spins, the world following it, or :spin its tumble, the
author's own to share, as :drift and :shove may be; or :follow a
quaternion of the author's it is turned as, held, turned in place by
the author; else :turn still, or not turned; :mask what it meets, 1
if not said; :info what the author has it carry, (:info); and any of the
Mover's numbers, :mass :drag :bounce :grind :grip :gyre and the rest,
(. mover :set). Its number, the Mover's body's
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

### :cast

```code
(. physics :cast from way far [r mask]) -> :nil | (thing t)
```

### :collide

### :fix

```code
(. physics :fix group kind place shape [:scale s :turn q :mask m]) -> id

a thing that never moves, of the world's static environment, a
stone, a wall: a body, no more, of a kind, at its place, of a shape
as (:add) takes, :scale so big, :turn turned, of a :mask; and of a
group, the author's key, a chunk of an environment made as it is
wanted and let go of together, (:unfix). Fixed things never meet
each other. A thing that meets one, with no handler of their kinds,
is bounced and shoved off it, all of the way. Its number, its body's
in the Collide, what a handler is given for it, and what (. collide
:near) and :cast say of it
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

what a thing meets from now: those whose mask shares a bit with it,
0 nothing, so one that is away for a while
```

### :meet

```code
(. physics :meet) -> physics

each two that meet this step handed to the handler of their kinds,
or gathered, (:gather), or bounced and shoved apart, the Mover's hit,
if neither, off a fixed thing all of the way, the ground a body of
the Mover's nothing moves; what a sense has in it only told, or
gathered, or kept, (:keep). The sweep itself gathers, keeps and
bounces, in VP, (. collide :routes) (:keep) (:bounces): only what a
handler is to be told comes back to be told here. Nothing to meet,
with no thing that moves of a body: the fixed never meet each other
```

### :move

```code
(. physics :move dt) -> physics

all moved on by dt, and the world's bounds kept as they move and
turn, turned again every so many steps as the world was made, if any
thing that moves has a body
```

### :mover

### :near

```code
(. physics :near p r [mask]) -> ((thing depth way) ...)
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

### :remove

```code
(. physics :remove thing) -> physics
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
reach. :mask what it senses, 1 if not said; every, how many steps
between its looks, the world's if not said. Its body's number, to
(:mask) it by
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
as it was if not said; its body made again of it, what it senses kept
```

### :step

```code
(. physics :step dt) -> physics

all moved on by dt, (:move), and each two things that meet handed to
the handler of their kinds, (:meet)
```

### :unfix

```code
(. physics :unfix group) -> physics

all the fixed things of a group gone, a chunk let go of
```

### :view

```code
(. physics :view eye sides far [mask sensors p half]) -> nums

the things an eye sees any of, no further than far and not out past
any of the sides, (. collide :view): each thing's number, a fixed
thing its own, a thing of several bodies once for each seen; the
same nums each time, and the way to each and how far, (:ways)
```

### :ways

```code
(. physics :ways) -> doubles

of the last (:view), the way from the eye to each thing it saw and
how far, four numbers each, in their order
```

### :within

```code
(. physics :within region p [mask sensors turn]) -> ((thing depth way) ...)
```

