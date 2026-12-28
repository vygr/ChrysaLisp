# Render-rows

```image
docs/reference/classes/Render-rows.cwb
```

## Render-work

```code
(Render-rows canvas child status frame_fn draw_fn what_fn) -> render

frames of a canvas, (rows-canvas), by this task or by a farm of child,
whose loop is (rows-child), a slice of the rows each. (frame_fn) -> str is all a
frame is of, asked once a frame; (draw_fn canvas frame y y1) -> num draws rows
of it, the same function the child has. How long a frame takes is said on
status, a Label, with (what_fn) -> str, what is drawn, "450 bubbles". It
starts in this task, (:nodes) has the nodes draw
```

### :mail

```code
(. render :mail idx msg) -> :nil | :t

what came to mailbox idx of the render's. :t if a frame that was out is
now whole and shown
```

### :next

```code
(. render :next) -> render

a frame of the moment: out with the nodes, or drawn here
```

### :nodes

```code
(. render :nodes on) -> :nil | :t

the frames drawn by all the nodes from the next, or by this task. :nil if it
is this task, as it is with no shared memory for the nodes to draw on
```

