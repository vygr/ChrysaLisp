# Loop

```image
docs/reference/classes/Loop.cwb
```

```code
(Loop file rate peak) -> loop

a loop of a recording, 16 bit mono at rate, made as loud as peak at
the most, and the kernel that reads it at a pitch; one of no recording,
not there or not that, is silent, (:feed) writing nothing
```

### :close

```code
(. loop :close) -> loop
```

### :feed

```code
(. loop :feed gain pitch echo dt) -> loop

the loop written to its stream ahead of what is heard, as loud as
gain, at pitch, 1 as it was made, and heard again late as loud as
echo; its stream opened the first time, and again if it was lost
```

### :part

```code
(. loop :part at step count) -> floats

count samples of the loop played from at, step on each
```

