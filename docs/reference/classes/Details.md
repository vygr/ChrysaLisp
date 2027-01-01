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
that takes the shorter, the most room to spare; or the other, going
up, if that is all of it already. Where the side that is slow has no ladder at
all, as in an app with knobs of one side only, the other steps down if it takes
enough of the time for that to help, and if it takes next to none it has back
what it let go of. Slow under slow_under frames a
second and fast over fast_over, else the usual
```

### :best

```code
(. details :best :t | :nil) -> :t | :nil

all of it while it is held, whatever that takes, or as it was. :t if that is a change
```

### :best?

```code
(. details :best?) -> :t | :nil
```

### :cpu

```code
(. details :cpu) -> detail
```

### :fit

```code
(. details :fit rate) -> :nil | :cpu | :gpu

the last second's rate gathered, and a step of the side that holds
the frames back if the balance is far enough under or over: :cpu or
:gpu if its rung moved. Held at its best it says nothing of that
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

### :status

```code
(. details :status) -> str

how far down each of the two is, for a status line, "" if neither
```

