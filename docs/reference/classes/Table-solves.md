# Table-solves

```image
docs/reference/classes/Table-solves.cwb
```

## Table-game

```code
(Table-solves name version) -> game

where the way was last asked for from, till when that is waited for, and what is said of what came of it.
Its one mailbox is the solver's
```

### :answer

```code
(. game :answer value) -> (str (move ...))

what is said of what the solver gave, :nil if that is nothing, and the way
```

### :asked_here?

```code
(. game :asked_here?) -> :t | :nil

is the match still where the way was asked for from
```

### :event

```code
(. game :event id msg) -> :t | :nil
```

### :looked

```code
(. game :looked) -> str

how that is, for the end of what it says of itself, (:stands)
```

### :looking?

```code
(. game :looking?) -> :t | :nil
```

### :mail

```code
(. game :mail idx msg)

what was found, if the match is still where it was asked for from: the moves are put in it after this place, and
it plays itself from here, till there is a move of the player's
```

### :solve

```code
(. game :solve)

the way from here looked for, and told to a new mailbox, so that what was asked before is not heard. Or, if it
plays itself or is at that already, it stops
```

### :solver

```code
(. game :solver) -> :nil | form

what finds the way from where the match is, (move ...), :nil if there is nothing to solve. All there is to know
of the place is in it: two that print the same are one
```

### :solving

```code
(. game :solving :t|:nil)

its button, lit while it looks for a way and plays it
```

