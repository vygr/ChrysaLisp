# Detail

```image
docs/reference/classes/Detail.cwb
```

```code
(Detail least [rung slow_under fast_over]) -> detail

a ladder of rungs from 0 to least, starting on rung, else 0, slow under
slow_under frames a second and fast over fast_over, else the usual
```

### :fit

```code
(. detail :fit rate) -> :t | :nil

the rung moved to what the last second's rate says, :t if it moved
```

### :hold

```code
(. detail :hold) -> detail

leave the rung where it is for a few seconds from now
```

### :rung

```code
(. detail :rung) -> num

the rung it is on, 0 all of it to least
```

