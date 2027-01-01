# Table-match

```image
docs/reference/classes/Table-match.cwb
```

```code
(Table-match opens) -> match
```

### :ended

```code
(. match :ended) -> +ended

how it stands where it is looked at
```

### :last?

```code
(. match :last?) -> :t | :nil
```

### :leaps

```code
(. match :leaps own man at) -> :nil | (square ...)

does a man who goes to a square, as the match has just come to where it is, leap there over others, and
what squares he comes down on between, or does he slide
```

### :lost?

```code
(. match :lost? +ended) -> :t | :nil

is it the one to move who has lost, when it ends so, and no draw
```

### :play

```code
(. match :play move) -> match

a move, one of (:legal), made where it is looked at, what was after that, and what was taken back, let go of
```

### :redo

```code
(. match :redo) -> match

the first of the moves taken back made again, if there are any, at the end of the game
```

### :result

```code
(. match :result) -> str

of the end of it, "1-0", "0-1", "1/2-1/2", or "*" for one that goes on
```

### :say

```code
(. match :say +ended [won]) -> match

ended by a word: the one to move gives it up, or both say it is a draw. Or won, as a PGN has it,
for what it does not say: the loser may have given up, or run out of time, in the other's turn
```

### :show

```code
(. match :show at) -> match

looked at after so many moves of it
```

### :start

```code
(. match :start from moves) -> match

a game from there of those moves, looked at where it has got to
```

### :to

```code
(. match :to from to) -> (move ...)

the moves there are from a square to another, more than one if a pawn is to be made another man
```

### :undo

```code
(. match :undo many) -> match

so many moves taken back, kept for (:redo)
```

