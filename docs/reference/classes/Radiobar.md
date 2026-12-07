# Radiobar

```image
docs/reference/classes/Radiobar.cwb
```

## Flow

```code
(Radiobar symbols [mode]) -> radiobar
```

### :action

```code
(. radiobar :action event) -> radiobar
```

### :add_button

```code
(. radiobar :add_button symbol) -> radiobar

a button more at its end, of a symbol's code or a text
```

### :get_selected

```code
(. radiobar :get_selected) -> :nil | idx
```

### :get_states

```code
(. radiobar :get_states) -> states
```

### :remove_button

```code
(. radiobar :remove_button index) -> radiobar

the button at index taken out, those after it one place on
```

### :set_selected

```code
(. radiobar :set_selected idx) -> this
```

### :set_states

```code
(. radiobar :set_states states) -> this
```

