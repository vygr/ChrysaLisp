# Language

```image
docs/reference/classes/Language.cwb
```

```code
(Language path [num path]) -> language

a model, by the folder its weights are in, that keeps so many tokens of a talk at the most, and the folder of a small
one that guesses for it, else one in a folder draft/ of its own or beside it
```

### :best_ask

```code
(. language :best_ask) -> :nil | ticket

the lists of what is most likely next. They are made one after another, and the last of them is the one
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

### :guess

```code
(. language :guess num num [float | :nil num]) -> (num ...)

what a small model thinks comes after that token, which is the next but is not heard yet, so many of them. They are
then heard with it, (:hear), and it is asked what it finds likely after each, (:likely place). Those before the
first that is not what it was to be are right, and the rest are taken back, (:only). With a least it is only those that
are as likely as that to be right, with all before them, as the small model sees it. With among each is one of so many
words, the first there are, a whole number of +part, which takes it less time
```

### :guess_list

```code
(. language :guess_list num num num) -> (str str)

the kernels of a guess of so many tokens after the next one, when it has heard so many, each one of so many words. The
first few of them are by themselves, so that the GPU is at those while it is given the rest
```

### :had_back

```code
(. language :had_back nums str) -> language

it is as it was when it had heard just these, and (:kept_bytes) was had of it
```

### :halves

```code
(. language :halves num [lambda]) -> (str ...)

the kernels of a go of so many tokens: what begins it, two halves for each layer, and what ends it. (each_half half)
is given each as it is made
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
(. language :kept_runs) -> ((buffer at length) ...)

where all there is of a talk is, in bytes: what the linear attentions have, and of each full one what it has of so
many tokens, and the drafter's
```

### :likely

```code
(. language :likely [num]) -> ((much id) ...)

the tokens that are the most likely next, the first of them first, no more than so many: after the last it heard, or
after that one of a few that it heard at once
```

### :load

```code
(. language :load [lambda]) -> language

the weights put on the GPU, a layer at a time, (said layer layers) told of each, and the room it works in
```

### :next_list

```code
(. language :next_list num) -> (str ...)

the kernels of this go, which may be made already
```

### :next_made

```code
(. language :next_made num) -> language

the kernels of the next go, if it is of so many tokens, made before they are wanted, while the GPU is busy
```

### :only

```code
(. language :only (num ...)) -> language

of those it has heard since (:guess) only these, the first of them, are so: the linear attentions are as they were and
are told of these again. All else that is kept is by where each token is, and is written over
```

### :piece_places

```code
(. language :piece_places) -> language

where each part of the table of pieces is, (file at stream), and the scales and the biases of all its rows, which are
kept: they are 4 bytes each, in two places of their own, and were two of the three times the disk is gone to for a row
```

### :piece_rows

```code
(. language :piece_rows (num ...)) -> (num ...)

the rows of the table of pieces that are of each token and those before it, a piece not going over an end
```

### :pieces_ahead

```code
(. language :pieces_ahead (num ...)) -> language

the disk told of those rows of the table, which it then brings side by side
```

### :put_by

```code
(. language :put_by num :nil | :t) -> language

what there is of a talk beside the keys and the values of its tokens put by in one of +put_most places, or had
back from there. What is fed to it after, (:go_on) has to be told of
```

### :read_pieces

```code
(. language :read_pieces (num ...)) -> language

those rows of the table put where the kernels have them: all their bytes, then the scales and then the biases
```

### :undo

```code
(. language :undo [:t | :nil]) -> language

the last (:only) given to the GPU, if it is not yet, and with put what the linear attentions keep put by after that, for
the next
```

### :undone

```code
(. language :undone) -> language

all that over, and let go of
```

