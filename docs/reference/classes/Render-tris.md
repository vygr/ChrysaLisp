# Render-tris

```image
docs/reference/classes/Render-tris.cwb
```

## Render

```code
(Render-tris canvas vfile pfile [cull]) -> render

frames of triangles on a canvas, drawn with the vertex shader and
the pixel shader of those two files. A triangle that faces away is
left out, as every mesh is wound so it can be, :front those that face
us instead, :none none: a draw of an open mesh says :none for itself,
(:frame). :flat is for a picture that is all a pixel shader's, a square
over all of it: none, and on the GPU no depth and a sample a pixel, and
then each draw of it and of its passes is so. For the nodes to draw,
and for the GPU on a node with no GUI, the canvas is one whose pixels
are shared, (canvas-shared). It starts on the GPU if this node has
one. A draw may name a pair of shader files of its own, for a scene
whose things are not all drawn alike, the sky and the land, (:frame)
```

### :files

```code
(. render :files) -> (vfile pfile)

the render's own two files, what a draw that names none is drawn
with, and a pass's draw must name, a pass having no pair of its own
```

### :forget

```code
(. render :forget) -> render

no mesh is known any more, and the farm, whose children have
them, is let go of: for a new scene
```

### :frame

```code
(. render :frame draws [passes]) -> :nil | :t

a frame, a list of (id vvals pvals [pictures files cull]): the
number of a mesh, the inputs of the vertex shader and of the pixel
shader for it, each a list of (name value), the pictures the pixel
shader reads from, canvases, in the order it has them, and then its
buffers, each a list of a :buf and its generation, the two files
of a pair of its own, (vfile pfile), if it is not drawn with the
render's, and a cull of its own, :none for an open mesh whose every
triangle is seen, if not the render's. Or each as (shader-strip)
takes it, (id vblock pblock [y y1 pictures files cull]), the blocks
made, by an app with a :here_fn. :t if it is whole and
shown, it was drawn here. :nil if it is out with a farm, and
(:busy) says when it no longer is; no more is given till then.
passes, for the GPU only, is a list of (name width height cull
draws [jitter]), each drawn first into a target the GPU's child
keeps by name, its draws as these are, each with its files; a draw
names what it drew as a picture "p " and the name, (shader-strip).
A mesh of instances is (mesh inst), and many of them alike but for
those numbers, a ground's squares say, are the one draw with a run
after them, (mesh inst run), a nums of the mesh and the instances of
each of the others, that an app may make the once and keep.
draws :same is those of the pass before, sent the once, and jitter,
(dx dy), moves all of the pass a part of a pixel, a sub-frame. A
frame not drawn by the GPU has no passes, and its draws that name
one are left out
```

### :gpu?

```code
(. render :gpu?) -> :nil | :t

is the next frame the GPU's to draw: only then are passes drawn,
(:frame), sub-frames say, lib/gpu/sub_frames.inc
```

### :here

```code
(. render :here draws) -> :t

a frame by native code in this task, a thing after another into the
one depth buffer, and shown
```

### :mail

```code
(. render :mail idx msg) -> :nil | :t

what came to mailbox idx of (:mboxes). :t if a frame that was out
is now whole and shown, the app may give the next
```

### :mesh

```code
(. render :mesh id verts [vfile]) -> render

a mesh frames are drawn of, by a number of the app's, never given
to another while this render lasts, even after (:unmesh): verts a
floats, the numbers of a vertex one after another as the vertex
shader has its attrs, the render's, or that of vfile for a mesh
drawn with a pair of its own, read the once
```

### :pair

```code
(. render :pair files) -> (vertex pixel [pipeline])

the shaders a draw is drawn with: the render's own if it names none,
else those of its two files, (vfile pfile), read the once, and
with them the pipeline it is drawn with here, made when first wanted
```

### :ready

```code
(. render :ready pairs) -> pairs

the pairs of shaders things will be drawn with, each (vfile pfile
[cull]), the cull as a draw's, built by the GPU before any of them
is wanted: the first frame that draws with a pair waits till it is
built, tenths of a second for one its driver has not met, seen as a
halt. As many are asked for at once as there are nodes for, +ready_most, and (:busy) is so till they
are built, and those still to be asked for given back: an app calls
this as its name is up, (hold-ready) of ./app_view.inc. None are
given back where the CPU draws, that has nothing to wait for
```

### :size

```code
(. render :size) -> (width height)

a frame in pixels, the canvas's at its scale
```

### :unmesh

```code
(. render :unmesh id) -> render

a mesh no longer drawn, let go of here. The children let go of a
mesh they have not drawn for a while of themselves, so an app whose
meshes come and go, chunks of a world, has no more kept than it
draws. The number is not given to another
```

