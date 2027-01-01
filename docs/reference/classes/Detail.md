# Detail

```image
docs/reference/classes/Detail.cwb
```

```code
(Detail least [rung]) -> detail

a ladder of rungs from 0 to least, starting on rung, else 0; and of
each, how many times a step up to it was soon stepped down from, and
when the last
```

### :best

```code
(. detail :best :t | :nil) -> detail
```

### :down

```code
(. detail :down now) -> :t | :nil

a step down, less, :t if there was one to take. One soon after a
step up to this rung counts against that step up
```

### :fails

```code
(. detail :fails rung now) -> num

how many times a step up to rung was soon stepped down from, less
one for each while since the last
```

### :hold

```code
(. detail :hold now) -> detail

leave the rung where it is for a few seconds from now, in seconds
```

### :kept

```code
(. detail :kept) -> num

the rung it goes by as it goes, whatever it is held at
```

### :least

```code
(. detail :least) -> num
```

### :reach

```code
(. detail :reach far now) -> num

how far over the balance is to be for a step up from here: far,
twice it for each time a step up to the rung above failed
```

### :rung

```code
(. detail :rung) -> num

the rung it is on, 0 all of it to least
```

### :settled?

```code
(. detail :settled? now) -> :t | :nil
```

### :up

```code
(. detail :up now) -> :t | :nil

a step up, more, :t if there was one to take
```

