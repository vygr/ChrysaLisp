# Table-desk

```image
docs/reference/classes/Table-desk.cwb
```

```code
(Table-desk (men men) [:t]) -> board

a table and its lamp, if the game has none of its own, and the men to come, white's and black's, each kind of man the shapes he is
built of, ((shape rise) ...), the first what stands on the board and each other so far up from the top of it
```

### :built

```code
(. board :built) -> board

all that stands still is there
```

### :clear

```code
(. board :clear) -> board

nothing on it, nor what casts the shade of that, if it is not to itself, :shades
```

### :clock

```code
(. board :clock (secs secs) (secs secs) :t|:nil) -> board

what each side has used shown, if there is a clock
```

### :ends

```code
(. board :ends round) -> (places places)

what is to be in the frame, and the same as it is turned all the way round, (table-fit-round), by an eye
that is so far round it
```

### :man

```code
(. board :man kind :t|:nil at own) -> board

a man put at a place, his kind from 0, as one of his side stands, and his own number, that what he is cut
from goes by
```

### :over

```code
(. board :over from to part high) -> place

where one is who goes over the others, off the board or back onto it, so much of the way: up at once and
down at the last
```

### :reads

```code
(. board :reads) -> ((buf gen) ...)

what a frame reads of it
```

### :room

```code
(. board :room) -> board

the shared memory its shapes and its things are in
```

### :send

```code
(. board :send) -> board

all there is on it now is what the next frame has
```

### :show

```code
(. board :show +part at :t|:nil) -> board

a mark on a square, of what a part is, small or about a man
```

