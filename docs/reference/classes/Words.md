# Words

```image
docs/reference/classes/Words.cwb
```

```code
(Words path) -> words

the tokens of the model whose vocab.json and tokenizer.json are in a folder
```

### :bytes_of

```code
(. words :bytes_of num) -> str

what a token is, "" of one that is no text
```

### :ids

```code
(. words :ids str) -> (num ...)

a text as tokens, none of them one that is no text
```

### :joined

```code
(. words :joined str) -> (num ...)

a piece that is no one token: its bytes, the two that make the least joined till none do
```

### :name

```code
(. words :name sym) -> num

one that is no text, by its name
```

### :piece

```code
(. words :piece str) -> (num ...)

a piece as tokens, kept for when it is met again
```

### :text

```code
(. words :text (num ...)) -> str
```

### :token

```code
(. words :token str) -> :nil | num

the token that is just these bytes
```

