# Turn

```image
docs/reference/classes/Turn.cwb
```

## Flow

```code
(Turn) -> turn
```

### :action

```code
(. turn :action event) -> turn

a slider moved is the angle it is of, the other two are left whole
```

### :get_turn

```code
(. turn :get_turn) -> (x y z)
```

### :set_turn

```code
(. turn :set_turn x y z) -> turn

the angles, and the sliders to them
```

### :spin

```code
(. turn :spin x y z) -> turn

turned on by so much about each
```

