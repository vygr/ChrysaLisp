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

### :load_words

```code
(. dictionary :load_words stream least most) -> dictionary

the words of a stream's lines, lib/text/english.txt's, split at
spaces, of plain letters a to z only, neither shorter than least
nor longer than most
```

### :pick

```code
(. dictionary :pick r) -> word

a word of a number r from 0 to 1, of the words in order, (:words),
so the word of a seed's number is the same on every node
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

