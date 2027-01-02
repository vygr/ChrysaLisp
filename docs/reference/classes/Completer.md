# Completer

```image
docs/reference/classes/Completer.cwb
```

```code
(Completer dictionary) -> completer
```

### :put

```code
(. completer :put text from to word choices at) -> (text cursor choices at)

a word put in the line in the place of what is from one place to another, and what the next Tab is to go by
```

### :tab

```code
(. completer :tab text cursor) -> (text cursor choices at)

the line after a Tab, the choices there are, and which of them is in it, -1 if none is yet
```

