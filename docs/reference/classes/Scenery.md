# Scenery

```image
docs/reference/classes/Scenery.cwb
```

```code
(Scenery [num (x y z)]) -> scenery

nothing there yet, its shapes to be so many floats on among those that are sent, of a
world that goes round so far each way, 0 one it does not
```

### :among

```code
(. scenery :among spans things lo hi at (lambda (at))) -> scenery

a thing put in a run, and again for each side of the world its box is over
```

### :box

```code
(. scenery :box) -> :nil | (lo hi)

the box round all of it, with no end a way that it goes round
```

### :lamp

```code
(. scenery :lamp at stuff size [own]) -> scenery

a lamp of a stuff, so big round, that lights as far as they all do, +vox_lamp_reach. What is seen of it is put
by its author
```

### :put

```code
(. scenery :put id at [:turn q :big num :stuff num :own num :also num]) -> scenery

one of a shape at a place, turned, so big, all of it of a stuff if not what
its shape says, with the app's own two numbers, the first how many are there
if not said
```

### :sent

```code
(. scenery :sent) -> floats

all a shader goes through, (nest-sent), nothing in the run of what moves, to be
put after it
```

### :shape

```code
(. scenery :shape shape) -> id

one that may be put, as often as is wanted, kept the once if there is one the same
```

### :shape_new

```code
(. scenery :shape_new shape) -> id
```

### :solids

```code
(. scenery :solids step (lambda (region at turn))) -> scenery

each box and ball a physics may meet of it, (nest-solids), where it is, once each
```

