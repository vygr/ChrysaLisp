# Map

```image
docs/reference/classes/Map.cwb
```

```code
(Map) -> map
```

### :copy

```code
(. map :copy) -> map
```

### :deep_copy

```code
(. map :deep_copy) -> map
```

### :drop

```code
(. map :drop lambda) -> (key ...)

every entry (lambda key val) is not :nil of let go of, and their keys
```

### :each

```code
(. map :each lambda) -> map
```

### :empty

```code
(. map :empty [count]) -> map | :t | :nil
```

### :empty?

```code
(. map :empty?) -> :t | :nil
```

### :erase

```code
(. map :erase key) -> map
```

### :find

```code
(. map :find key) -> :nil | val
```

### :insert

```code
(. map :insert key val) -> map
```

### :memoize

```code
(. map :memoize key lambda) -> val
```

### :move

```code
(. map :move) -> map
```

### :resize

```code
(. map :resize num_buckets) -> map
```

### :size

```code
(. map :size) -> size
```

### :some

```code
(. map :some lambda) -> :nil | val
```

### :tolist

```code
(. map :tolist) -> list
```

### :update

```code
(. map :update key lambda) -> val
```

