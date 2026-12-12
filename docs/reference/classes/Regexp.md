# Regexp

```image
docs/reference/classes/Regexp.cwb
```

## Search

```code
(Regexp [num_buckets]) -> regexp
```

### :compile

```code
(. regexp :compile pattern [whole_words]) -> :nil | meta

the pattern is made group 0. For whole words the word break tests
go outside that group, so they apply to the pattern as a whole, not
just to its first and last alternatives.
```

### :match?

```code
(. regexp :match? text meta) -> :t | :nil
```

### :search

```code
(. regexp :search text meta) -> matches

each leftmost match from the end of the last, the native passing over
where none may begin; an empty match at the end of the text only if no
match ended there
```

### :search_lines

```code
(. regexp :search_lines lines meta) -> (matches ...)

the matches of each line, as :search gives them, every line searched
in one native call: its matches in one nums, each its line, start,
end and slots
```

