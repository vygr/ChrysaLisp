# Details

```image
docs/reference/classes/Details.cwb
```

```code
(Details cpu_least gpu_least [cpu_rung gpu_rung slow_under fast_over]) -> details

two ladders, (Detail), one of what the CPU does for a frame, building
it, how many draws and how far, and one of what the GPU does, how much
to a pixel: a machine may have a fast CPU and a slow GPU, or the other
way, or both slow or fast. Each frame the app says how long each side
took, (:frame), and each second, (:fit), only the side that holds the
frames back moves: down, the one that takes the longer; up, the one
that takes the shorter, the most room to spare; or the other, if that
side has no ladder at all, as an app with knobs of one side only
has, or going up, is all of it already. After one moves the other is held a few seconds, so the times
settle first
```

### :cpu

```code
(. details :cpu) -> detail
```

### :fit

```code
(. details :fit rate) -> :nil | :cpu | :gpu

the side that holds the frames back fitted to the last second's
rate, :cpu or :gpu if its rung moved
```

### :frame

```code
(. details :frame cpu gpu) -> details

how long a frame took of each side, the same units each
```

### :gpu

```code
(. details :gpu) -> detail
```

### :hold

```code
(. details :hold) -> details
```

