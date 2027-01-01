# Smooth

```image
docs/reference/classes/Smooth.cwb
```

```code
(Smooth lit (bar bar) [(+smooth rung rays)]) -> smooth

by its buttons, *smooth* and *rays*, set to what was kept of the last one, (:kept), or to its edges and a hunt for
how many rays
```

### :anew

```code
(. smooth :anew) -> smooth

what is seen is to be another, so nothing of the picture so far is of use
```

### :best

```code
(. smooth :best :t | :nil) -> :nil

held, it comes to its best a frame at a time, by itself, (:draw)
```

### :best?

```code
(. smooth :best?) -> :t | :nil

is it held still and as good as it gets
```

### :done?

```code
(. smooth :done?) -> :t | :nil

held still, would one more frame be no better
```

### :draw

```code
(. smooth :draw vals reads moving [pictures]) -> smooth

a frame, (. lit :draw), of what moves or is still
```

### :fit

```code
(. smooth :fit rate) -> :t | :nil

the last second's rate, by which there are more or fewer rays from here if it hunts for how many, but if it was
still for some of that, as then it says nothing, nor if it is, and may be given no more frames at all
```

### :force

```code
(. smooth :force num) -> smooth

so many rays from here as it moves, 0 for it to hunt for how many
```

### :frame

```code
(. smooth :frame cpu gpu) -> smooth

how long a frame took of each side
```

### :kept

```code
(. smooth :kept) -> (+smooth rung rays)

to be kept by an app, and given the next (Smooth)
```

### :kind

```code
(. smooth :kind) -> +smooth
```

### :next

```code
(. smooth :next) -> smooth

its button of how many rays pressed: a hunt, then two, as one is none of it smoothed, and on to all there are
```

### :pick

```code
(. smooth :pick) -> smooth

what its buttons have now, one of them pressed
```

### :rays

```code
(. smooth :rays) -> num

how many rays what is smoothed has as it moves
```

### :status

```code
(. smooth :status) -> str

of its rays as it moves, for a line of status
```

