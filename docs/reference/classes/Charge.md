# Charge

```image
docs/reference/classes/Charge.cwb
```

```code
(Charge cost every pause back) -> charge

a gun's, full: what a shot takes of it, how long at least from one to
the next, how long after the last it begins to come back and how fast
then, a second
```

### :ready?

```code
(. charge :ready? seconds [shots]) -> :t | :nil

may it fire now, with enough for so many shots, 1 if not said
```

### :spend

```code
(. charge :spend seconds) -> charge

a shot of it fired
```

### :step

```code
(. charge :step seconds dt) -> charge

it comes back by dt, if it has been still long enough and is not
full, or over it; and what its bar stands for eased to what it
has while over full, or to 1
```

