# Window

```image
docs/reference/classes/Window.cwb
```

## View

```code
(Window) -> window
```

### :add_child

```code
(. window :add_child child) -> window
```

### :close

```code
(. window :close) -> window

off the screen, as :open put it on
```

### :constraint

```code
(. window :constraint) -> (width height)
```

### :dispatch

```code
(. window :dispatch event) -> :t | :nil

standard action and keyboard event dispatching
```

### :drag_mode

```code
(. window :drag_mode rx ry) -> (drag_mode drag_offx drag_offy)
```

### :draw

```code
(. window :draw) -> window
```

### :event

```code
(. window :event event) -> window
```

### :fit

```code
(. window :fit [flag]) -> window

the size it would have, where it is, as far as the screen lets it
```

### :layout

```code
(. window :layout) -> window
```

### :middle

```code
(. window :middle) -> window

the least size it can be, in the middle of the desktop it is on. One
opened there does it again as the desktop is sized, +event_layout
```

### :mouse_down

```code
(. window :mouse_down event) -> window
```

### :mouse_move

```code
(. window :mouse_move event) -> window
```

### :open

```code
(. window :open [place]) -> window

on the screen, at the front, the size it wants where view-locate says,
its border and shadow free to be off the screen, so one as big as
the screen has all within them on it, not made smaller by them.
One that has placed itself, a place of its own to go back to, says
:here, and one for the middle of the screen, not where the pointer
is, :middle
```

### :theme

```code
(. window :theme name) -> window

the theme of the desktop is now this one. Each symbol font this
task has is changed for the same size of the new theme's, here
and in every view of the window that holds it, then the window is
laid out again and drawn. A view has a font, not the name of one,
so it is by which font it is that one is found. What an app made
with another font, of its own, is left as it is
the user's *env* has the theme's fonts, the screen has them already,
and each view given a variant finds it again, (view-resolve). One
given a font of the theme by hand, not by its variant, is found by
which font it is
```

### :tip

```code
(. window :tip event) -> window

a view's time for showing its tip has come, the mail of its timer
```

### :typing

```code
(. window :typing event) -> :nil | :t

is an event a key of a text field, one that is typed in it: that is the
field's alone, whatever an app does with its keys. A key let go is
sent where its press was, so none is left held
```

