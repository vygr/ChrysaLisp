# Syntax

```image
docs/reference/classes/Syntax.cwb
```

```code
(Syntax) -> syntax

default colours and state
```

### :colorise

```code
(. syntax :colorise str [whole]) -> array

a cell a byte, or whole, a cell a character, for text that is only read
assign colours
```

### :get_keywords

### :get_state

### :line_compress

```code
(. syntax :line_compress line tab_width) -> line
```

### :line_expand

```code
(. syntax :line_expand line tab_width) -> line
```

### :set_colors

```code
(. syntax :set_colors fmap) -> syntax
```

### :set_state

### :tokenize

```code
(. syntax :tokenize line) -> (token_list state_list)

the state a line ends in is kept here for the next, see
(tokenize-line), which is this without a syntax made
```

