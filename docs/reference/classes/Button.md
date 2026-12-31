# Button

```image
docs/reference/classes/Button.cwb
```

## Label

```code
(Button) -> button

with :highlighted :t it is drawn brighter, as one that is on is
```

### :constraint

```code
(. button :constraint) -> (width height)

a picture has no words. Those of a button that may be one in another
theme are measured before it is laid out
```

### :draw

```code
(. button :draw) -> button
```

### :drop

```code
(. button :drop) -> :nil | (kind argb)

one of a window's own, drawn as a picture
```

### :face

```code
(. button :face) -> argb

the colour of its face, 0 if it has none: its paper, or if that is
clear, one of a bar, the user's for a bar
```

### :groups

### :inset

```code
(. button :inset) -> (left top right bottom)

the user's room round a group, on the sides that are its outside
```

### :layout

```code
(. button :layout) -> button
```

### :mouse_down

```code
(. button :mouse_down event) -> button
```

### :mouse_enter

```code
(. button :mouse_enter event) -> button
```

### :mouse_exit

```code
(. button :mouse_exit event) -> button
```

### :mouse_move

```code
(. button :mouse_move event) -> button
```

### :mouse_up

```code
(. button :mouse_up event) -> button
```

### :show_tip

```code
(. button :show_tip) -> button
```

### :solid

```code
(. button :solid) -> :nil | :t | (x y width height radius location)
```

