# Hull

```image
docs/reference/classes/Hull.cwb
```

```code
(Hull solids [deep baked]) -> hull

a mesh as what may be met, of its closed solids, (mesh-solids): the
bound of each and its planes, and the bound of them all, in the
mesh's own space, hollows no deeper than deep filled, +hull_fill of
its size if not said; or of what (hull-bake) gave of them, baked, when
they are not looked at
```

### :meet

```code
(. hull :meet from way) -> :nil | t

how far of its way, 0 to 1, a line from a place first meets a solid
of the mesh, in the mesh's own space
```

### :near

```code
(. hull :near at r) -> :nil | (depth out)

how far in r of a solid of the mesh a place is, of the one it is
most in, and the way out, square to the face it is nearest
```

### :shape

```code
(. hull :shape) -> (centre turn bound)

the one bound of all of it, (bound-bake)
```

### :shapes

```code
(. hull :shapes) -> ((centre turn bound) ...)

the bound of each of its solids, as a world's (:fix) takes a shape,
for what is loose there to meet
```

