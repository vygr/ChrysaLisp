# Jointed

```image
docs/reference/classes/Jointed.cwb
```

```code
(Jointed [pull]) -> jointed

nothing yet; pull how fast what is let go falls faster, a vec3, the
earth's if not said
```

### :angle

```code
(. jointed :angle joint) -> angle
```

### :away

```code
(. jointed :away part mass) -> jointed

a part that is of another world, where a thing of so many kilograms
has it, all of that behind it: it goes on as (:send) says, falls for
nothing and stands on nothing, but what meets it is met as by the
whole thing, and gives way as that would. 0 for one that gives none
```

### :ball

```code
(. jointed :ball a b at axis across [lean twist]) -> id

two parts held together at a place, turning every way about it, an
ankle, a shoulder: axis is the way that is straight, across one square
to it, as they are now, and it leans off straight no further than
lean, all the way if not said. It twists about its own length as it
will, round and round, unless twist says how far either way: a foot that
is longer than it is wide is to have one. Its angle is how far it leans
```

### :clear

```code
(. jointed :clear) -> jointed

all its parts and joints gone, the solids kept
```

### :design

```code
(. jointed :design) -> floats

how it is made, as the kernel has it, its parts, its joints, the shapes
of its parts and the pairs of parts that may meet, all but those a
joint holds together, two that stand on nothing, or one of no shape; made again only as one is added, and what it
meets then is as nothing
```

### :drive

```code
(. jointed :drive joint aim [most stiff damp]) -> jointed

the motor of a joint to bring it to an angle, turning no harder than
most; :nil to let go of it, and then damp is the drag of the joint,
none if not said. The rest is as it was, if not said. The aim of a
ball joint is two angles, a doubles: its second part leant about the
way across, and about the way ahead, that is across x axis; and a third
if it is one that does not twist all the way, how far, 0 if not said
```

### :forget

```code
(. jointed :forget) -> jointed

what it was near and what it met are as nothing, so it takes its grips anew
```

### :hinge

```code
(. jointed :hinge a b at axis [low high]) -> id

two parts held together at a place, turning about axis, a vec3 of
length 1, both in the world as the parts are now, and that its angle
0; from low to high if said
```

### :kick

```code
(. jointed :kick part push [at]) -> jointed

a part hit, by so many newton seconds, at a place in the world, its
middle if not said
```

### :open

```code
(. jointed :open joint) -> double

how far apart its two places are, metres
```

### :part

```code
(. jointed :part place half mass [turn]) -> id

a box, half its sizes, of so many kilograms, 0 one that nothing
moves: it stands, or goes as (:send) says, and what it meets gives way
```

### :place

### :press

```code
(. jointed :press part) -> double

how hard it was pressed on in the last step, newtons, by all it met
```

### :roll

```code
(. jointed :roll joint speed most) -> jointed

the motor of a wheel, a hinge with no ends: to turn so fast, radians
a second, turning no harder than most
```

### :run

```code
(. jointed :run state_of dt) -> state_of

a state, (:state), on by dt, as this is made and driven, and nothing of this
but what it is near and meets is changed: a step is (:state), this, and (:took),
and this may be done by another made alike, on another node
```

### :send

```code
(. jointed :send part place turn vel spin) -> jointed

a part put at a place, turned, going so fast and spinning so: one of
0 kilograms goes on so whatever it meets, a lift, a hammer
```

### :shapes

```code
(. jointed :shapes part ((at half [turn grip]) ...)) -> jointed

what a part meets the world by, boxes, each its middle and turn in
the part's own space, half its sizes and how well it grips, the
world's grip if not said: the one box it was made as, till this
```

### :solids

```code
(. jointed :solids solids) -> jointed

what the parts stand on, a list of +solid
```

### :spin

### :state

```code
(. jointed :state) -> (state middles)

how its parts are, as the kernel has it, floats: places are from the
first part's, as near as a single is, so they are small and exact
```

### :step

```code
(. jointed :step dt) -> jointed

all of it on by dt, seconds
```

### :took

```code
(. jointed :took state_of) -> jointed

its parts are as a state that was run, (:run)
```

### :turn

### :under

```code
(. jointed :under place most) -> :nil | (far way)

how far straight under a place the first of the solids is, 0 if it
is in one, no further than most, and the way out of its face there
```

### :vel

