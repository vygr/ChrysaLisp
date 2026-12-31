# Label

```image
docs/reference/classes/Label.cwb
```

## View

```code
(Label) -> label
```

### :add_child

```code
(. label :add_child child) -> label
```

### :constraint

```code
(. label :constraint) -> (width height)
```

### :draw

```code
(. label :draw) -> label
```

### :layout

```code
(. label :layout) -> label
```

### :set_text

```code
(. label :set_text text) -> label

a label lays its text out once, so lay it out again for a new one
```

### :solid

```code
(. label :solid) -> :t | :nil

as (:ctx_panel) draws it: with round corners in the theme and no
border it is still a square, but words on the window's own paper have
none drawn
```

