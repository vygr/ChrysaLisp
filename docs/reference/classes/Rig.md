# Rig

```image
docs/reference/classes/Rig.cwb
```

```code
(Rig bones) -> rig

a machine of those bones, each as its parent is turned, none off
```

### :bone

```code
(. rig :bone name) -> :nil | num
```

### :each

```code
(. rig :each (lambda (name at turn) ...)) -> rig

each bone still on, where it is in the world and how it is turned
```

### :off

```code
(. rig :off name) -> ((name at turn) ...)

a bone shot off, and all joined on by it: those that were still on,
each where it was and how turned, for what falls
```

### :on?

```code
(. rig :on? name) -> :t | :nil
```

### :place

```code
(. rig :place name [at]) -> doubles

where a place in a bone's frame is in the world, a muzzle, or its
joint
```

### :pose

```code
(. rig :pose at turn [held]) -> rig

every bone's place and turn in the world, the root's joint at at and
turned so; each bone's after its parent's, as they are in order. held
is one for each bone, (place turn) of one that something else has
where it is, a body of a physics world, or :nil: what is joined on
by a held one goes with it
```

### :put

```code
(. rig :put name turn [at]) -> rig

once posed, a bone's turn in the world, and where it is if that is
not its joint, what is joined on by it as it was: a foot's, laid on
the ground
```

### :reach

```code
(. rig :reach upper lower to way [end]) -> place

once posed, the limb of the bones upper and lower, the one joined on
by the other, reaching for to, bent toward way, (limb-reach): where
its end is. Their lengths are the lower's joint and the end's, the
bone's joined on by the lower, which is put there, its turn left
```

### :turn

```code
(. rig :turn name turn) -> rig

a bone turned from how its parent is, from the next pose
```

### :way

```code
(. rig :way name) -> doubles

the way a bone looks, its minus z, in the world
```

