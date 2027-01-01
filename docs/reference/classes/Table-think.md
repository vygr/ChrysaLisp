# Table-think

```image
docs/reference/classes/Table-think.cwb
```

```code
(Table-think child table power mate task_mbox reply_mbox [most]) -> think

those who think of a move, so many of them at the most, each a child of that file, (table-thinks). What they
know is kept from move to move in the table, a buf all have, that has room for 2 to power positions. A win
is worth mate, less how many moves off it is
```

### :begin

```code
(. think :begin mind) -> think

a position begun to be thought of, that a mind has
```

### :heard

```code
(. think :heard msg) -> :t | :nil

what came to the reply mailbox, :t if the best is known deeper by it
```

### :job

```code
(. think :job) -> job

the next to be done: half of them as deep as is wanted next, the rest one deeper
```

### :known?

```code
(. think :known?) -> :t | :nil

there is no more to be had by going on: a mate is seen to its end, or it is as deep as it goes
```

### :launched

```code
(. think :launched msg) -> think
```

### :refresh

```code
(. think :refresh) -> think
```

### :state_of

```code
(. think :state_of mind) -> str

all of a position a child is to know, a game's own
```

### :stop

```code
(. think :stop) -> think

left off, its best is what it is. The farm goes, as the work of it is done
```

