# :canvas

```image
docs/reference/vp_classes/canvas.cwb
```

## :view

## Lisp Bindings

### (canvas-clear canvas argb x y w h)

### (canvas-clip canvas kind data)

### (canvas-clip-blur-runs runs x y w h boxes [clip])

### (canvas-clip-runs rec)

### (create-canvas width height scale flags)

### (create-canvas-pixmap pixmap)

### (canvas-fbox canvas x y w h)

### (canvas-fill canvas argb)

### (canvas-flip-x canvas canvas)

### (canvas-fpoly canvas x y mode list)

### (canvas-paint canvas kind data)

### (canvas-plot canvas x y)

### (canvas-resize canvas canvas)

### (canvas-swap canvas flags)

### (canvas-target canvas)

### (canvas-tile canvas data x1 y1 x2 y2)

## VP methods

### :blur_line3 -> gui/canvas/blur_line3

```code
inputs
:r0 = the line's first int (ptr)
:r1 = its length (ints)
:r2 = from one to the next (bytes)
:r3 = two work lines, each length + 2 * (box + 1) ints, the widest (ptr)
:r4 = its three boxes, each its width and how far it reaches back,
longs (ptr)
trashes
:r0-:r1, :r4-:r14
```

### :blur_pair3 -> gui/canvas/blur_pair3

```code
inputs
:r0 = the line's first pair of ints, 8 byte aligned (ptr)
:r1 = its length (pairs)
:r2 = from one pair to the next (bytes)
:r3 = two work lines, each length + 2 * (box + 1) longs, the widest (ptr)
:r4 = its three boxes, each its width and how far it reaches back,
longs (ptr)
trashes
:r0-:r1, :r3-:r14
info
as (:blur_line3), two lines side by side, two columns of the mask, a
pair of ints a long, read and written the once, each line its own sums
in a register of its own, so both are as one line alone has them
```

### :clip_valid -> gui/canvas/clip_valid

```code
inputs
:r0 = nums object (ptr)
outputs
:r0 = 0 if not a +clip run set, else not (long)
trashes
:r0, :r3-:r9
info
its rows not less than 0, its places there and rising, and its last
row's runs in it
```

### :create -> gui/canvas/create

```code
inputs
:r0 = width (pixels)
:r1 = height (pixels)
:r2 = aa scale (uint)
:r3 = canvas flags (uint)
outputs
:r0 = 0 if error, else canvas object (ptr)
trashes
:r0-:r7, :r14, :d0-:d15
```

### :create_pixmap -> gui/canvas/create_pixmap

```code
inputs
:r0 = pixmap object (ptr)
outputs
:r0 = 0 if error, else canvas object (ptr)
trashes
:r0-:r5, :r14, :d0-:d15
```

### :deinit -> gui/canvas/deinit

```code
inputs
:r0 = canvas object (ptr)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r4, :d0-:d15
```

### :fbox -> gui/canvas/fbox

```code
inputs
:r0 = canvas object (ptr)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = w (pixels)
:r10 = h (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9, :r12, :d0-:d15
```

### :fpoly -> gui/canvas/fpoly

```code
inputs
:r0 = canvas object (ptr)
:r1 = x (fixed)
:r2 = y (fixed)
:r3 = winding mode (winding_odd_even, winding_none_zero)
:r4 = list of path objects (ptr)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r14, :d0-:d15
```

### :init -> gui/canvas/init

```code
inputs
:r0 = canvas object (ptr)
:r1 = vtable (pptr)
:r2 = width (pixels)
:r3 = height (pixels)
:r4 = aa scale (uint)
:r5 = canvas flags (uint)
outputs
:r0 = canvas object (ptr)
:r1 = 0 if error, else ok
trashes
:r1-:r7, :d0-:d15
```

### :init_pixmap -> gui/canvas/init_pixmap

```code
inputs
:r0 = canvas object (ptr)
:r1 = vtable (pptr)
:r2 = pixmap object (ptr)
outputs
:r0 = canvas object (ptr)
:r1 = 0 if error, else ok
trashes
:r1-:r5, :d0-:d15
```

### :mask_clip -> gui/canvas/mask_clip

```code
inputs
:r0 = the mask's first int (ptr)
:r1 = its x (pixels)
:r2 = its y (pixels)
:r3 = its width (pixels)
:r4 = its height (pixels)
:r5 = a +clip run set, nums object (ptr)
:r6 = from one row to the next (ints)
trashes
:r0, :r2-:r14
info
each int of the mask times the clip's coverage there, >> 7, none
where the clip has none: a blur kept to a clip before it is made runs
```

### :pick -> gui/canvas/pick

```code
inputs
:r0 = canvas object (ptr)
:r7 = x (pixels)
:r8 = y (pixels)
outputs
:r0 = canvas object (ptr)
:r1 = color (argb)
trashes
:r1-:r8
```

### :plot -> gui/canvas/plot

```code
inputs
:r0 = canvas object (ptr)
:r7 = x (pixels)
:r8 = y (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r8
```

### :read -> gui/canvas/read

```code
inputs
:r0 = canvas object (ptr)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r14, :d0-:d15
info
the texture of the canvas is read back into its pixmap. The
canvas is given a new pixmap, premultiplied, so one that was
freed is made again, and one that is shared is left alone.
```

### :set_clip -> gui/canvas/set_clip

```code
inputs
:r0 = canvas object (ptr)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
:r10 = y1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r2, :r7-:r10
```

### :set_edges -> gui/canvas/set_edges

```code
inputs
:r0 = canvas object (ptr)
:r1 = list of path objects (ptr)
:r2 = x (fixed)
:r3 = y (fixed)
:r4 = y scale (int)
outputs
:r0 = canvas object (ptr)
:r11 = min_x (fixed)
:r12 = min_y (fixed)
:r13 = max_x (fixed)
:r14 = max_y (fixed)
trashes
:r1-:r14, :d0-:d15
```

### :span -> gui/canvas/span

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9, :r12, :d0-:d15
info
coverage is 0x0 to 0x80
```

### :span_capture -> gui/canvas/span_capture

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r4, :r6, :d0-:d15
info
coverage is 0x0 to 0x80. The run recorded, y x x1 coverage, on the
end of clip_data, a nums
```

### :span_clip -> gui/canvas/span_clip

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r2-:r6, :r12, :d0-:d15
info
coverage is 0x0 to 0x80. Of the runs of row y of the clip, those in
order along it, each part of x to x1 in one is given to clip_span
```

### :span_linear -> gui/canvas/span_linear

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9
info
t is u, a0 + ax x + ay y of the paint, and the step of the 256 its
top 8 bits of fraction
```

### :span_noclip -> gui/canvas/span_noclip

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9
info
coverage is 0x0 to 0x80. The canvas's span field, which :fpoly, :fbox
and :span call, may be this or any of the spans of gui/canvas/paint.vp:
what a call through it trashes is the union of theirs, as a virtual
method's is of its overrides, cmd/trace.lisp +pointer_families. :fpoly
and :fbox keep nothing in a register over it but :r0, they load all
they want again from their frames, so a span may trash all but :r0
```

### :span_radial -> gui/canvas/span_radial

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9, :r12, :d0-:d1
info
t is the length of u and v, the root of :sys_math :q_sqrt, and of a
gradient with a focus so much of u more, +paint_focus
```

### :span_row -> gui/canvas/span_row

```code
inputs
:r0 = canvas object (ptr)
:r1 = coverage (long)
:r7 = x (pixels)
:r8 = y (pixels)
:r9 = x1 (pixels)
:r2 = the colors of x to x1, argb not premultiplied (puint)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r9
info
coverage is 0x0 to 0x80. Each pixel as :span_noclip does its one color,
the alpha by the coverage, premultiplied, then blended, so a row of one
color is what :span_noclip draws of it to the byte
```

### :swap -> gui/canvas/swap

```code
inputs
:r0 = canvas object (ptr)
:r1 = canvas upload flags (uint)
outputs
:r0 = canvas object (ptr)
trashes
:r1-:r14, :d0-:d15
```

### :vtable -> gui/canvas/vtable

