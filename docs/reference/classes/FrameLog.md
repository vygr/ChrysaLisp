# FrameLog

```image
docs/reference/classes/FrameLog.cwb
```

```code
(FrameLog file parts) -> log

a log to a file, written from the first line, of the parts of a frame
named, in the order they end
```

### :add

```code
(. log :add name [n]) -> log

n more of a count, 1 if not said
```

### :frame

```code
(. log :frame) -> log

a frame begun; the longest from one beginning to the next kept, the
second's worst
```

### :got

```code
(. log :got name) -> num

a count so far this second
```

### :line

```code
(. log :line now rate head tail) -> seconds

a second's line: when, the rate, the fields of head, the parts, the
fields of tail; its counts and times let go; the seconds since the
first line
```

### :mark

```code
(. log :mark part) -> log

part of the frame ended, its number in the parts
```

### :ms

```code
(. log :ms us) -> str

microseconds of the frames of this second as milliseconds a frame,
to a tenth
```

### :quit

```code
(. log :quit why) -> :t

the last line, QUIT and why
```

### :turn

```code
(. log :turn forward up) -> log

how the view turned: :upsides, a frame upside down; :nods, a turn
from pitching up to down or back; :sways, from turning one way to the
other; each more than a little
```

