# Language

```image
docs/reference/classes/Language.cwb
```

```code
(Language path [num]) -> language

a model, by the folder its weights are in, that keeps so many tokens of a talk at the most
```

### :close

```code
(. language :close)

all of it on the GPU let go of, what there is of it if it was not all there
```

### :forget

```code
(. language :forget) -> language

as it is before the first token of a talk
```

### :go_on

```code
(. language :go_on nums) -> language

it is as it was when it had heard just these
```

### :had_back

```code
(. language :had_back nums str) -> language

it is as it was when it had heard just these, and (:kept_bytes) was had of it
```

### :halves

```code
(. language :halves num) -> (str ...)

the kernels of a go of so many tokens: what begins it, two halves for each layer, and what ends it
```

### :hear

```code
(. language :hear (num ...) [lambda lambda]) -> num

tokens taken, how many of them, all but if (stop?) is given and says so. (:likely) is then what would be next.
(look half) is called after each half of a layer if it is given
```

### :kept_bytes

```code
(. language :kept_bytes) -> str

all that is kept of a talk, so it can be had back another day
```

### :kept_runs

```code
(. language :kept_runs) -> ((at length) ...)

where in the state all there is of a talk is, in bytes: what the linear attentions have, and of each full one what
it has of so many tokens
```

### :likely

```code
(. language :likely) -> ((much id) ...)

the tokens that are the most likely next, the first of them first, no more than so many
```

### :load

```code
(. language :load [lambda]) -> language

the weights put on the GPU, a layer at a time, (said layer layers) told of each, and the room it works in
```

### :piece_rows

```code
(. language :piece_rows (num ...)) -> (num ...)

the rows of the table of pieces that are of each token and those before it, a piece not going over an end
```

### :put_by

```code
(. language :put_by num :nil | :t) -> language

what there is of a talk beside the keys and the values of its tokens put by in one of +put_most places, or had
back from there. What is fed to it after, (:go_on) has to be told of
```

### :read_pieces

```code
(. language :read_pieces (num ...)) -> this

those rows of the table put where the kernels have them: all their bytes, then the scales and then the biases
```

