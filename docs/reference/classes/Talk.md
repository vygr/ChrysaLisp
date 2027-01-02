# Talk

```image
docs/reference/classes/Talk.cwb
```

```code
(Talk path [num path]) -> talk

one that is talked with: a model, in the folder it was given out in, that keeps so many tokens at the most, and a small
one that guesses for it
```

### :ask

```code
(. talk :ask body lambda) -> talk

a question, as a server is asked it, and what comes of it told as a server would say it, (talk_told event),
that gives :stop to leave off. (talk_told :nil) is now and then, with nothing to say
```

### :close

```code
(. talk :close)

the memory of the GPU let go of
```

### :hear

```code
(. talk :hear nums lambda) -> :t | :nil

what it has not heard of these heard, from the longest of what was put by that they begin with. :nil if it was
stopped
```

### :hear_head

```code
(. talk :hear_head nums lambda) -> :t | :nil

what it is told of itself heard, as it was another day if it was the same then, on disc, as it is long and seldom
another. :nil if it was stopped
```

### :ids

```code
(. talk :ids (str | sym ...)) -> nums
```

### :load

```code
(. talk :load [lambda]) -> talk
```

### :pick

```code
(. talk :pick float) -> num

the next token, by chance as likely as it is thought to be, or the most likely if there is no heat
after as much of a guess as is right
```

### :put_by

```code
(. talk :put_by)

what was heard put by, over the one that was gone on from the longest ago, or has the same
```

### :say

```code
(. talk :say num) -> talk

the next token heard, which may be already, as the next of a guess. If not it is heard with a new guess of what is
after it
```

### :settle

```code
(. talk :settle) -> talk

what it heard of a guess that was not right taken back
```

