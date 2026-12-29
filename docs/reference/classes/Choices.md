# Choices

```image
docs/reference/classes/Choices.cwb
```

```code
(Choices many) -> choices

what so many choose, one after another, and what each earns by it, as they are at it,
to be learnt from
```

### :add

```code
(. choices :add which choice) -> choices

one of them has chosen again
```

### :end

```code
(. choices :end which) -> choices

the end of one, that what it chooses next has no part in
```

### :pay

```code
(. choices :pay which much) -> choices

earned, or lost, by one of them
```

### :settle

```code
(. choices :settle which) -> run

what one has earned is laid to what it chose last, if it is not at an end
```

### :told

```code
(. choices :told) -> (run ...)

the runs of all that chose anything, for (chooser-learn)
```

