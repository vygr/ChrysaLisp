# Textfield

```image
docs/reference/classes/Textfield.cwb
```

## Label

```code
(Textfield) -> textfield
```

### :constraint

```code
(. textfield :constraint) -> (width height)
```

### :draw

```code
(. textfield :draw) -> textfield

the ink of its words, the hint's or the text's, is found as it is
drawn, in the window it is in. Laid out it may be in nothing yet,
a window of a page of Docs that is being made
```

### :get_text

```code
(. textfield :get_text) -> text
```

### :key_down

```code
(. textfield :key_down event) -> textfield
```

### :layout

```code
(. textfield :layout) -> textfield
```

### :mouse_down

```code
(. textfield :mouse_down event) -> textfield
```

### :mouse_move

```code
(. textfield :mouse_move event) -> textfield
```

### :mouse_up

```code
(. textfield :mouse_up event) -> textfield
```

### :set_text

```code
(. textfield :set_text text) -> textfield
```

### :solid

```code
(. textfield :solid) -> :t | :nil
```

