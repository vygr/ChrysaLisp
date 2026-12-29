# Minimap

```image
docs/reference/classes/Minimap.cwb
```

```code
(Minimap) -> minimap

none on show till it has a place, (:place), and a plan, (:plan)
```

### :clear

```code
(. minimap :clear) -> canvas

what is over the plan taken off, to be drawn again, and then (:show)
```

### :dot

```code
(. minimap :dot x z argb [rim size]) -> minimap

one that is at a place of the world, a dot of its colour, size times as big
```

### :draw

```code
(. minimap :draw) -> minimap

the plan drawn, fitted to its size
```

### :hide

```code
(. minimap :hide) -> minimap

off the picture, till (:place)
```

### :mine?

```code
(. minimap :mine? id) -> :t | :nil

is a view of an id one of the map's
```

### :on_picture

```code
(. minimap :on_picture id rx ry) -> :nil | (rx ry)

where on the picture a pointer is that is over a view of an id, if that is
the map's
```

### :place

```code
(. minimap :place backdrop size) -> :t | :nil

on show in the top right of a picture of a size, (w h), in front of all
there is on its backdrop: a child added is put at the back. :t if it was
made again, a picture of another height
```

### :plan

```code
(. minimap :plan plan lo) -> minimap

the plan it shows, and where in the world the corner of that is, x and z
```

### :point

```code
(. minimap :point x z) -> (x y)

a place of the world on it, fixeds
```

### :show

```code
(. minimap :show) -> minimap
```

### :world

```code
(. minimap :world rx ry) -> :nil | (x z)

the place of the world, doubles, a pointer there on the picture is at, if
it is over the map
```

