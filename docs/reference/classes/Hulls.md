# Hulls

```image
docs/reference/classes/Hulls.cwb
```

```code
(Hulls cell) -> hulls

a world of hulls, its grid's cells so big, (Collide)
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
(. hulls :meet from way) -> :nil | (t id)

how far of its way, 0 to 1, a line from a place first meets a hull,
and which: exact, however far it goes and however thin what it meets
```

### :near

```code
(. hulls :near place r) -> :nil | (depth out id)

how far in r of a hull a place is, of the one it is most in, the way
out of it, and which
```

### :place

```code
(. hulls :place id model) -> hulls

a hull moved to where its mesh is drawn now
```

### :put

```code
(. hulls :put hull model) -> id

a hull in the world, placed as its mesh is drawn, by its matrix,
turned and moved, not sized
```

