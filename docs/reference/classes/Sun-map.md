# Sun-map

```image
docs/reference/classes/Sun-map.cwb
```

```code
(Sun-map texels vfile) -> sun_map

two maps, texels square, and the render that draws them, whose own
vertex shader is that of vfile, as (Render-tris). Its frames are
always read back onto the map's pixels, and it is never let go of
for want of frames, it has them only now and then
```

### :busy

```code
(. sun_map :busy) -> :nil | :t

a map is being drawn, the next is not to be given yet
```

### :close

```code
(. sun_map :close) -> sun_map
```

### :draw

```code
(. sun_map :draw lens draws) -> sun_map

the other map drawn, draws as (. render :frame) takes them, each
thing with the vertex shader that places it by lens, its input
sun_lens. It is the map read once it is whole, (:mail)
```

### :lens

```code
(. sun_map :lens) -> :nil | mat4

the sun's view the map that is whole was drawn with, :nil before
the first is
```

### :picture

```code
(. sun_map :picture) -> canvas

the map that is whole, for a draw to name as its picture
```

### :poll

```code
(. sun_map :poll) -> :nil | :t

after mail of the render's mailboxes, (. render :read): :t if the
map being drawn is whole now, and is the one read
```

### :render

```code
(. sun_map :render) -> render

the render that draws the map, for its meshes, (:mesh), (:unmesh),
and its mail, (:mail), (:tick)
```

### :texels

```code
(. sun_map :texels) -> num
```

### :whole

```code
(. sun_map :whole) -> sun_map

the map being drawn is whole: it is the one read from now, a
generation on, so a GPU that has a copy of it copies it afresh,
(shader-strip-texture)
```

