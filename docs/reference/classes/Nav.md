# Nav

```image
docs/reference/classes/Nav.cwb
```

```code
(Nav at way [up]) -> nav

at a place, facing a way, its up the world's if not said
```

### :check

```code
(. nav :check aim dt) -> nav

got there: near the end of its path, or its goal with no path, not
waiting on a route; then on to the next, :next_fn, or stopped there.
Stuck: aiming somewhere, but gone less in :stuck_secs than
:stuck_least of how far its :cruise goes
```

### :go

```code
(. nav :go to [via]) -> nav

off to a place, by the places via, its route asked for now
```

### :matrix

```code
(. nav :matrix) -> mat4x4

its turn as a matrix, of a model's frame
```

### :refine

```code
(. nav :refine path) -> nav

a route made fit, by its :refine_fn, and followed, or waited on
```

### :right

```code
(. nav :right) -> way
```

### :routed

```code
(. nav :routed path [more]) -> nav

the path it follows, or with more, added to the end of the one it
has, what it has been along trimmed
```

### :state

```code
(. nav :state [state]) -> state | nav

what it is and is doing, data to keep or send; or set again from it
```

### :step

```code
(. nav :step dt) -> nav

a step of dt seconds: steered at its aim, round what is in the way,
turned toward that, upright as it would be, its speed sprung to what
it would go, and on; there, or stuck, told so
```

