# Dictionary

```image
docs/reference/classes/Dictionary.cwb
```

```code
(Dictionary [num_buckets]) -> dictionary
```

### :commonest

```code
(. dictionary :commonest words) -> words

the most used of them first, and of those alike the shorter
```

### :count_words

```code
(. dictionary :count_words stream) -> dictionary

how often each word is used in a text, for (:used) to go by. None is put in the dictionary
```

### :extend

```code
(. dictionary :extend prefix) -> str

what every word a prefix starts goes on with, as far as they are all the same, "" if there is none. Of those
that have been met, (:count_words), if any has: words nobody writes would stop it short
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

### :met

```code
(. dictionary :met) -> (word ...)

every word that has been met, in the dictionary or not, in lower case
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

### :spell

```code
(. dictionary :spell word) -> (word ...)

the words a misspelt one may be, the likeliest first: those one slip away, a sound written another way, two
letters the wrong way round, one of a double or another left out, one too many, or another, and if there is none those two away. How
likely is by the slip and by how common the word is
```

### :used

```code
(. dictionary :used word) -> num

how common a word is, 0 if it was not met, and one more each time twice as often
```

### :words

```code
(. dictionary :words) -> (word ...)

every word, in order, the same on every node, to be picked by number
```

