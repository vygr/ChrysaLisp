# Table

```image
docs/reference/classes/Table.cwb
```

## Table-desk

```code
(Table (men men) [:t]) -> board

a board of 64 squares on its table, with a chess clock, and no men on it; is its a1 a light square, where it is
a dark one in Chess
```

### :aside

```code
(. board :aside :t|:nil slot) -> doubles

where a man who is taken stands
```

### :at

```code
(. board :at place) -> :nil | at

the square a place of the top of the board is on
```

### :clock

```code
(. board :clock (secs secs) (secs secs) :t|:nil) -> board

the clock as it is when white and then black have used so long, and had as the last move was made, that the
red hands show, and one of them is to move, whose button is up, and the other's down
```

### :place

```code
(. board :place at) -> doubles

the middle of a square
```

