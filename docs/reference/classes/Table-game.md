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

### :auto_time

```code
(. game :auto_time) -> us

how long there is from one move to the next of a game that plays itself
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

### :close

```code
(. game :close)

the window goes: what it holds of its own is let go of
```

### :event

```code
(. game :event id msg) -> :t | :nil

is it an event of its own, which is then seen to
```

### :go

```code
(. game :go) -> :t | :nil

the match is at another place: does the game see to it how that is come to, and not as men go, (table-go)
```

### :keep

```code
(. game :keep) -> :nil | tree

what it has of its own to be found again as it is next opened
```

### :keep_back

```code
(. game :keep_back tree)

what it kept so, had back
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

### :lamp

```code
(. game :lamp) -> (at way big)

the lamp that comes on as it gets dark: where it shines from, which way, and how big it is, for how soft its
shadows are
```

### :lately

```code
(. game :lately (str ...) at) -> str

the last moves before a place in the match, as the line of status has them
```

### :lay

```code
(. game :lay) -> :t | :nil

all that moves laid on the board and sent, if it is no men, (table-lay)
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

### :man_box

```code
(. game :man_box at man) -> (lo hi)

the box about a man on a square, or all there are of them, that he is picked by where he is seen
```

### :materials

```code
(. game :materials num :t|:nil) -> (name ...)

what each +part is of in a set, the lamp lit or not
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

### :pointer

```code
(. game :pointer msg buttons (x y)) -> :t | :nil

the pointer on the picture, if it does what the game says and not what it does to men and a board
```

### :pressed

```code
(. game :pressed at) -> :t | :nil

a square is clicked by a person whose move it is: is that something of the game's own, which is then done
```

### :put

```code
(. game :put) -> :t | :nil

all that moves put where it is now, if it is the game that moves it, (table-put), glide :nil once it is there
```

### :redo

```code
(. game :redo) -> :t | :nil

the same of what is made again
```

### :result_as

```code
(. game :result_as result) -> result

what a file says of how a game ended, white's first
```

### :solving

```code
(. game :solving :t|:nil)

the button of one that solves itself, in its :solve_bar, lit while it looks for a way and plays it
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

### :sun_way

```code
(. game :sun_way way) -> way

where the sun's light comes from, and the moon's, where the day has it if the game does not say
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

### :undo

```code
(. game :undo) -> :t | :nil

what was done last taken back, if the game says how much that is: else it is a move, and the machine's
answer to it, one after the other
```

### :warns

```code
(. game :warns) -> str

what the one to move is to know, after that it is theirs
```

