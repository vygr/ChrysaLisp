# Shadows

```image
docs/reference/classes/Shadows.cwb
```

```code
(Shadows maps [most own_texels own_soft own_casts own_each]) -> shadows

the shade of a light by these maps of the world, (shadow-map), no more
than three, and a map of its own for up to most objects, 4 of them if
not said, 2048 pixels across, of the casters own_casts, 1. Each is
drawn every frame, or only those of the own_each biggest in the view
and any that must, and of the rest one a frame, by turns
```

### :drawn_from

```code
(. shadows :drawn_from name) -> :nil | eye

where the eye was as the map of that name was last drawn, :nil before
it is: a land whose shape goes by the eye, lib/mesh/morph.inc, is on
the map as it was from there, and is looked up there so
```

### :frame

```code
(. shadows :frame render way eye forward sides) -> shadows

what maps there are this frame, and which of them are to be drawn:
way the unit way to the light, or :nil for none, the light down or
its shade not wanted, forward the eye's, and sides the view's,
(view-sides). None if the GPU does not draw the render's frames
```

### :made

```code
(. shadows :made key) -> (vals pictures)

the maps a draw is to read, its object's own if it has one, those of
the world, and as there is room the other objects', the biggest
first, made once a frame for each key
```

### :on?

```code
(. shadows :on?) -> :t | :nil
```

### :own

```code
(. shadows :own key mid halves [must]) -> shadows

an object that is to have a map of its own this frame, key whatever
tells it from others: the middle of the box its map is to hold, of
it and of the ground round it its shade falls on if that is to be as
sharp, and the three half ways of the box, its longest first. One
that must have it is the last to lose it as the GPU can not keep up
```

### :owns

```code
(. shadows :owns asked eye sides most pixels due) -> shadows

which of the objects that asked have their own this frame, most of
them and any that must, those biggest in the view, each map fitted
to what is seen of it and put on due
```

### :passes

```code
(. shadows :passes draws_fn) -> passes

the maps to be drawn, for (. render :frame). (draws_fn vals near casts
key) gives the draws of what casts into one: vals the inputs of each
that have its view, near for (shadow-box? near lo hi), is any of a box
to be on it, casts the mask of the casters, and key whose own it is,
or the name of the map of the world. Each draw names its files
```

### :pictures

```code
(. shadows :pictures [key]) -> pictures

and its pictures, to go before those the draw's own shader declares
```

### :rung

```code
(. shadows :rung rung) -> shadows

on that rung, 0 all of it, one past the last the last
```

### :rungs

```code
(. shadows :rungs) -> num

how many rungs down there are to take
```

### :stale

```code
(. shadows :stale [name]) -> shadows

what the map of that name holds has changed, or all of them: it is
drawn again at the next frame
```

### :status

```code
(. shadows :status) -> str

how many maps the frame drew, and how many objects have their own,
for a line of status, "" if there are none
```

### :vals

```code
(. shadows :vals [key]) -> ((name val) ...)

the inputs of lib/gpu/shaders/shadows.shader, for a draw of the object
of that key, or of anything else: the very same list all the frame
```

### :way

```code
(. shadows :way) -> :nil | way

the way to the light the maps are drawn by, a step behind it at most
```

### :wide

```code
(. shadows :wide name wide) -> shadows

that map of the world to be no less than wide now, and as much
deeper, for an eye that backs off: by steps, an eighth of an octave
each, its pixels staying the size they are between
```

