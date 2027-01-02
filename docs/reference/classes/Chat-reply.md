# Chat-reply

```image
docs/reference/classes/Chat-reply.cwb
```

```code
(Chat-reply lambda) -> reply

an answer as it comes: each bit of it is told, (chat_told :thought text) of what it thinks to itself and
(chat_told :text text) of what it says
```

### :call

```code
(. reply :call pmap)

a bit more of a tool it calls, one of several by its number
```

### :event

```code
(. reply :event str)

one thing it says, JSON
```

### :feed

```code
(. reply :feed str) -> reply

so many bytes more, that may end anywhere
```

### :heard

```code
(. reply :heard event)

one thing it says
```

