# Mover

```image
docs/reference/classes/Mover.cwb
```

```code
(Mover [wrap]) -> mover

bodies in a box that goes on every way, wrap its size each way, a place
out of one side in at the other; or in all of space. Its :flow_fn,
(flow_fn place) -> :nil | velocity, the velocity of what a body is in
there, a river's, a current's, the wind's, that drag takes it to
```

### :add

```code
(. mover :add place [vel spin shove]) -> id

a body at a place, going at a velocity, tumbling by a spin, a shove
to go, each the app's own doubles, or new; its numbers as not said
```

### :attract

```code
(. mover :attract pairs reach soft k) -> mover

the pulls of a step, all in one go: pairs a nums, three numbers a
pair, two bodies and how many steps the pair stands for, as a world
gathers them, (. physics :gather). Each two no further apart than
reach, round the box, are pulled each toward the other: its velocity,
or its kick if it takes one up, made more along the way between them
by k times the steps, times the other's :pull, over the square of how
far and soft more, and over how far. A softened pull of mass, a
gravity, the further the less. Done in VP, move-attract
```

### :block

```code
(. mover :block) -> list

what a hit reads and changes of the bodies, for the native of it
```

### :boxes

```code
(. mover :boxes a b way depth ha hb bounce grind) -> mover

two boxes meeting, a and b, b :nil for a fixed thing, way of length
1 from a to b, depth how far one is in the other, ha and hb their
half sizes: kicked apart at the corners of each in the other, those
as deep as the deepest less depth, a few rounds over them, as a
solver does, each point closing kicked to part, the more by bounce
if it came in faster than 0.5, and its slide taken by grind as far
as the kick allows, each turned as hard as a box its size, a
kinematic one not at all, as heavy as can be; then shoved apart by
all the shove still owed, the lighter the more, off a fixed thing
all of it. All of it in VP, move-boxes, lib/physics/lisp.vp
```

### :face

```code
(. mover :face id way) -> mover

the way a body faces, its velocity turned to it as fast as :align
```

### :hit

```code
(. mover :hit a b way depth ra rb [ease arm_a arm_b]) -> closing

two bodies meeting, way of length 1 from a to b, depth how far one is
in the other, ra and rb how far each reaches to where they meet: if
coming together, bounced apart along the way, the lighter the more,
as little as the less of their :bounce; the slide across taken down
by their :grind and spinning each by their :grip, the smaller the
faster, as a wheel rolls; and shoved apart, the lighter the more,
ease of the shove if not all, eased in by their steps; and if arm_a
or arm_b, the way from the middle of a or b to where they meet, a hit
off its middle spins it, by its :gyre. How fast they were closing,
under 0, or 0. All of it in VP, move-hit, lib/physics/lisp.vp, as a
world's sweep has it of what meets with no handler
```

### :impulse

```code
(. mover :impulse id dv) -> mover

a kick, its velocity to change by dv over its mass, taken up as
fast as its :take
```

### :mass

```code
(. mover :mass id) -> double

0 for a kinematic body, as heavy as can be
```

### :place

```code
(. mover :place id) -> doubles
```

### :push

```code
(. mover :push id dv [k]) -> mover

its velocity to change by k of dv, 1 if not said, whatever its
mass: at once, or as a kick taken up as fast as its :take
```

### :remove

```code
(. mover :remove id) -> mover

a body gone, its number used again
```

### :set

```code
(. mover :set id key val ...) -> mover

a body's numbers: :mass; :drag, its damping, a share a second of how
much faster it goes than what it is in, still, or its :flow, a
velocity of its own, or the mover's :flow_fn of where it is; :accel,
a steady acceleration, gravity or a thrust held, :nil none; :top its
most speed, 0 none; :cruise a speed its drag takes it down to and no
further, 0 none, so only what is over it is damped, a flow not used; :take how fast it takes up a kick, a share a
second, 0 at once; :rate how fast a shove eases in, a share a second;
:bounce; :grind the share of a sideways slide a hit takes; :grip how
hard that slide spins it; :spin_top; :gyre how far out its mass is, on
average, so how hard a hit off its middle spins it, 0 not at all; :align how fast its velocity
turns to the way it faces, a share a second; :follows the body whose
velocity it has, -1 none, and :follow_rate how fast it comes to it, a
share a second, 0 at once; :kinematic :t or :nil; :pull how hard it
pulls what is near it, (:attract), its pull's mass, 0 not at all, and
:pulls_back :t if what it pulls will be told of the same pair the
other way, so of two such the pair is pulled the once; :settle a speed
under which its shove holds it up, or puts it up out of a fixed box,
(:boxes), but no higher, so things in each other as they come to rest
are not all put up out of that, a heap that grows, 0 never
```

### :shove

```code
(. mover :shove id d [as_now]) -> mover

its place to change by d more, eased in over its steps, never a jump;
or as_now, d all it is still to change, a correction measured afresh
each step, so it does not add up while it is easing in
```

### :spin

```code
(. mover :spin id dw) -> mover

its spin made faster about a way, no faster than its :spin_top, if
it has one
```

### :step

```code
(. mover :step dt [caller]) -> mover

each body moved on dt seconds: as much of its kick taken up as it
takes in the time; its velocity come to its leader's if it follows
one, turned to the way it faces, damped by its drag, no faster than
its top; its place on by it and by as much of its shove as eases in,
kept in the box; turned on as fast as it tumbles. A kinematic body
moved only by its shove. Done in VP, move-step, the flows of the
mover's :flow_fn found first, for the bodies it moves with drag and
no flow of their own, all in the one (callback), in the env of who
asked, so it sees its own names, not these
```

### :turned

```code
(. mover :turned id) -> doubles

how one that spins is turned now, a quaternion
```

### :vel

```code
(. mover :vel id) -> doubles
```

