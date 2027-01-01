# Table

```image
docs/reference/classes/Table.cwb
```

```code
(Table (men men) [:t]) -> board

a board on its table with no men on it, those to come, white's and black's, each kind of man the shapes he is
built of, ((shape rise) ...), the first what stands on the board and each other so far up from the top of it;
and is its a1 a light square, where it is a dark one in Chess
```

### :clear

```code
(. board :clear) -> board

nothing on it
```

### :clock

```code
(. board :clock (secs secs) (secs secs) :t|:nil) -> board

the clock as it is when white and then black have used so long, and had as the last move was made, that the
red hands show, and one of them is to move, whose button is up, and the other's down
```

### :man

```code
(. board :man kind :t|:nil at own) -> board

a man put at a place, his kind from 0, as one of his side stands, and his own number, that what he is cut
from goes by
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

