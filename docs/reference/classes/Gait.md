# Gait

```image
docs/reference/classes/Gait.cwb
```

```code
(Gait apart stride lift high) -> gait

a walk of feet so far either side of the middle, steps of stride, each
foot lifted so high and the hips high over them
```

### :feet

```code
(. gait :feet) -> ((at yaw up) (at yaw up))

the left foot's and the right's place, how it faces, and how far
through its step it is, 0 standing to 1, for its toe
```

### :hips

```code
(. gait :hips x z) -> (at lean)

where the hips are over a body at x z, and how far they lean to the
right, -1 to 1: over the ground the feet are on, dipped as a foot
comes down, toward the foot that stands
```

### :home

```code
(. gait :home side x z yaw) -> (x z)

where a foot stands under a body there facing yaw, 0 minus z, a turn
to the right more: side 0 the left, 1 the right
```

### :stand

```code
(. gait :stand x z yaw ground [caller]) -> gait

both feet set down under a body there. The ground, (ground x z), is
run in the env of who asked, (callback), so it sees its own names
```

### :step

```code
(. gait :step x z yaw speed dt ground) -> :nil | (side at)

the walk on by dt, the body now at x z facing yaw, going speed along
it, less back: the foot that came down, if one did, and where
```

