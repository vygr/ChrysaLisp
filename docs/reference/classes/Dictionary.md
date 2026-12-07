# Dictionary

```image
docs/reference/classes/Dictionary.cwb
```

```code
(Dictionary [num_buckets]) -> dictionary
```

### :find_matches

```code
(. dictionary :find_matches prefix) -> (word ...)
```

### :find_various

```code
(. dictionary :find_various prefix [context]) -> (word ...)
```

### :insert_word

```code
(. dictionary :insert_word word) -> dictionary
```

### :sort

```code
(. dictionary :sort) -> dictionary
```

### :words

```code
(. dictionary :words) -> (word ...)

every word, in order, the same on every node, to be picked by number
```

