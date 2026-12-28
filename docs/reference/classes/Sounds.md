# Sounds

```image
docs/reference/classes/Sounds.cwb
```

```code
(Sounds rows [root]) -> sounds

the recordings of an app loaded by the one call and let go of by the
one, (:close), each by a name: rows ((name file ...) ...), a file as it
is named in root, media/sounds/ if not said, without its .wav. With no
audio service, or no such file, a name has none, and to play it is
nothing
```

### :add

```code
(. sounds :add name sound) -> sounds

one more recording by a name, nothing if sound is :nil
```

### :close

```code
(. sounds :close) -> sounds

all of them let go of
```

### :many

```code
(. sounds :many name) -> num

how many there are by that name
```

### :pick

```code
(. sounds :pick name [which]) -> :nil | sound

the which'th by that name, round from the first past the last, or
any one of them at random
```

### :play

```code
(. sounds :play name [as (sfx-play)]) -> :nil | voice

any one by that name played, (sfx-play)
```

