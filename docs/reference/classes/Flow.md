# Flow

```image
docs/reference/classes/Flow.cwb
```

## View

```code
(Flow) -> flow
```

### :constraint

```code
(. flow :constraint) -> (width height)
```

### :draw

```code
(. flow :draw) -> flow

with :filled a colour that is under what is in it, else nothing is
```

### :layout

```code
(. flow :layout) -> flow
```

### :set_states

```code
(. flow :set_states states) -> flow

each button of a bar lit, or not, by its state in a list
```

### :solid

```code
(. flow :solid) -> :t | :nil
```

