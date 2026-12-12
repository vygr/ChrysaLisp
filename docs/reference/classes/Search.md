# Search

```image
docs/reference/classes/Search.cwb
```

```code
(Search) -> search
```

### :compile

```code
(. search :compile pattern) -> :nil | meta
```

### :match?

```code
(. search :match? text meta) -> :t | :nil
```

### :search

```code
(. search :search text meta) -> matches
```

### :search_lines

```code
(. search :search_lines lines meta) -> (matches ...)

the matches of each line, a :search each
```

