# Grains

```image
docs/reference/classes/Grains.cwb
```

```code
(Grains file rate peak) -> grains

the grains of a recording, 16 bit mono at rate, made as loud as peak
at the most; one of no recording, not there or not that, is silent,
(:play) making none
```

### :close

```code
(. grains :close) -> grains
```

### :feed

```code
(. grains :feed) -> grains

the grains sounding written to the stream ahead of what is heard,
(:mix); the stream opened when there are any, and again if it was
lost, closed by the service when none have sounded a while
```

### :mix

```code
(. grains :mix count) -> floats

the next count frames of the grains sounding, summed, stereo, each
sample of the left then the right, held to what a 16 bit sample
holds; those that have ended let go of
```

### :play

```code
(. grains :play start length attack release gain pan) -> grains

a grain: the section of the recording from start, seconds, as long
as length, round from its end to its start, risen over attack and
dying away over release, as loud as gain, from pan, -1 the left to
1 the right, as loud either side together whatever it is
```

### :seconds

```code
(. grains :seconds) -> seconds

how long the recording is
```

