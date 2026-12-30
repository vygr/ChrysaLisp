# Hulls

```image
docs/reference/classes/Hulls.cwb
```

```code
(Hulls) -> hulls

a world of hulls, none in it yet
```

### :bound

```code
(. hulls :bound id)

the box round one where it is
```

### :drop

```code
(. hulls :drop id) -> hulls

a hull let go of
```

### :frame

```code
(. hulls :frame id) -> (at turn)

where a hull is and how it is turned
```

### :meet

```code
(. hulls :meet from way) -> :nil | (t id ...)

how far of its way, 0 to 1, a line from a place first meets a hull,
and which, its path: exact, however far it goes and however thin what
it meets
```

### :near

```code
(. hulls :near place r) -> :nil | (depth out id ...)

how far in r of a hull a place is, of the one it is most in, the way
out of it, and which, its path
```

### :place

```code
(. hulls :place id model) -> hulls

a hull moved to where its mesh is drawn now
```

### :put

```code
(. hulls :put hull model [round]) -> id

a hull, or other hulls, in the world, placed as its mesh is drawn, by
its matrix, turned and moved, not sized. round, hulls that turn about
their z, along this one's: bounded however they are turned, so to
place them turned on moves no bound
```

### :refit

```code
(. hulls :refit id) -> hulls

hulls in this one bounded again, by what is in them now
```

### :round

```code
(. hulls :round) -> (centre :nil bound)

the one bound of all that is in it however it is turned about its z
```

### :round?

```code
(. hulls :round? id) -> :t | :nil

is one bounded however it is turned
```

### :shape

```code
(. hulls :shape) -> (centre :nil bound)

the one bound of all that is in it now, square to its axes
```

