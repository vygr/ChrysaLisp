# Particles

```image
docs/reference/classes/Particles.cwb
```

```code
(Particles meshes life) -> particles

the pieces flying of each kind, the kind's mesh of meshes, each
lasting life seconds: of each its pieces, a floats, and the times
they were added, (born kind count), the oldest first
```

### :add

```code
(. particles :add kind born pieces) -> particles

pieces of a kind, (particle-piece)s, born now, seconds, which is
no sooner than the last were
```

### :clear

```code
(. particles :clear) -> particles

none flying
```

### :count

```code
(. particles :count) -> num

how many are flying
```

### :draws

```code
(. particles :draws seconds vvals pvals pictures files [cull]) -> draws

those older than life let go of, a draw of each kind that has any,
its mesh and its pieces, vvals given seconds and life, the vertex
shader's of files the library's, and a cull of its own if given,
:none for a face seen from either side, a disc's
```

### :trim

```code
(. particles :trim seconds [upto]) -> particles

the pieces older than life let go of, and the oldest more, as they
were added, while there are more than upto
```

