# Loop

```image
docs/reference/classes/Loop.cwb
```

```code
(Loop file) -> loop

a loop of a recording, a .wav cut to loop; one that is not there is
silent
```

### :close

```code
(. loop :close) -> loop
```

### :feed

```code
(. loop :feed gain pitch echo dt) -> loop

the loop as loud as gain, at pitch, 1 as it was made, and heard
again late as loud as echo of that, dt seconds since it was last told
```

