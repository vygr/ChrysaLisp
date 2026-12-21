# Fires

```image
docs/reference/classes/Fires.cwb
```

```code
(Fires mesh most) -> fires

the fires burning, no more than most, each (at size born life own key
vel lit gone): where its foot is, how big, when it was lit and how long
it burns, a number of its own, what it is on, :nil as it falls, how
fast, how much it has caught, 0 to 1, and how far it has gone since
its last ember, (particle-trail)
```

### :add

```code
(. fires :add at size life seconds key [vel]) -> fires

one lit, on what its key says, or :nil to fall, thrown at vel if
given, till it is on something; the first lit let go of if there are too many
```

### :clear

```code
(. fires :clear) -> fires
```

### :count

```code
(. fires :count) -> num
```

### :douse

```code
(. fires :douse at r [spared]) -> fires

those within r of a place put out for good, stamped on, but those
whose key is spared, (spared key), on what walks about
```

### :draws

```code
(. fires :draws seconds lens eye files) -> draws

all of them that have caught a draw, if there are any
```

### :embers

```code
(. fires :embers) -> pieces

what the last step's sparks left behind them, (particle-piece)s
```

### :lights

```code
(. fires :lights seconds eye bright far) -> lights

the light of each, (light-of), so bright a metre of its size,
flickering, the less the further off, none at far, so one coming to
be among the nearest does not jump
```

### :smoke

```code
(. fires :smoke seconds dt rate) -> pieces

what smoke those burning gave off in the last dt, each rate puffs a
second, fewer as it dies down, going up from its top, bigger the
bigger it is, (particle-piece)s for a Particles of the app's, its
gravity the wind's
```

### :step

```code
(. fires :step seconds dt where under) -> fires

each moved to where what it is on is, (where key) -> (at rests) |
:nil, catching if that rests, else going out; one whose is gone falls, till there is something under it to burn on,
(under at) -> (at key) | :nil; the burnt out let go of
```

