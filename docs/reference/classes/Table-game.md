# Table-game

```image
docs/reference/classes/Table-game.cwb
```

```code
(Table-game name version) -> game

its name, and the version of what is kept of it; how many mailboxes it has of its own, from +select_size;
how high a man of each kind is, and half how wide, for one to be picked by where he is seen; the words
for how a game ends, by +ended; is a1 a light square; and its famous games, a file, the folder of downloads/ its others go in, and
how the name of such a file ends
```

### :asks

```code
(. game :asks) -> :nil | str

what it asks of the one playing
```

### :board

```code
(. game :board) -> board

what it is played on, its men to come, a (Table-desk)
```

### :called

```code
(. game :called) -> str

what the way it has gone is called
```

### :choose

```code
(. game :choose (move ...)) -> :nil | move

of more than one way from a square to another, the one to go, or :nil and it asks, those kept in made
```

### :event

```code
(. game :event id msg) -> :t | :nil

is it an event of its own, which is then seen to
```

### :key

```code
(. game :key scode) -> :t | :nil

is a key that is pressed its own, which is then seen to
```

### :known

```code
(. game :known) -> :nil | move

a move the machine makes with no thought
```

### :mail

```code
(. game :mail idx msg)

what came to a mailbox of its own
```

### :making

```code
(. game :making) -> (what left)

what the first frame waits for, and how much of it is left, (hold-on?)
```

### :men

```code
(. game :men) -> (men men)

white's men and black's, (Table)
```

### :names

```code
(. game :names) -> str

who plays a game that is shown, before all else that is said
```

### :open

```code
(. game :open)

the window is there, and what there is to play at, but nothing of how it was left
```

### :result_as

```code
(. game :result_as result) -> result

what a file says of how a game ended, white's first
```

### :stands

```code
(. game :stands +ended :t|:nil) -> str

how it stands, or how it ended, black to move or white
```

### :stuffs

```code
(. game :stuffs num) -> :nil | (name ...)

what white's body, trim and jewel are of in a set, and black's, if not as the set has them
```

### :thinker

```code
(. game :thinker task_mbox reply_mbox) -> think

who thinks of the machine's moves: has :deep and :best, and (:begin mind) (:stop) (:known?) (:refresh)
(:launched msg) (:heard msg), mind what the match has as its :mind. :nil for a game with no machine to play
```

### :timed

```code
(. game :timed text) -> :nil | ((us us) ...)

what each side had used of its time at each place of the match, just read of that text, if it tells
```

### :warns

```code
(. game :warns) -> str

what the one to move is to know, after that it is theirs
```

