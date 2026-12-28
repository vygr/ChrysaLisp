# Farm

```image
docs/reference/classes/Farm.cwb
```

## Fmap

```code
(Farm fnc_create fnc_destroy size) -> farm

the nodes that were asked for a task and could not start it. They are
not asked again while this farm lasts: a node need not be one that
runs what it is sent, see docs/ai_digest/alien_nodes.md
the children started again before they were up, and when they were,
each doubles how long the next of its kind is given
```

### :back

```code
(. farm :back n) -> farm

so many started of those let go of, or as many as there are
```

### :close

```code
(. farm :close) -> farm

close tasks
```

### :grow_to

```code
(. farm :grow_to want) -> farm

children started till there are want, for a (:grown) of its own:
it is (:refresh) that calls that, and has what is wanted here
```

### :grown

```code
(. farm :grown) -> farm

after a refresh, a farm stays the size it was made
```

### :let_go

```code
(. farm :let_go key) -> farm

a child that has gone of its own accord, and there is nothing for
one to do: none is started in its place till there is, (:back)
```

### :nodes

```code
(. farm :nodes) -> nodes

the nodes a child may be started on, all those that have not refused
```

### :place

```code
(. farm :place key nodes) -> nodes

where the child of key is asked for, any of them
```

### :refresh

```code
(. farm :refresh [timeout]) -> :t | :nil

scan known nodes and update map, merge local node here as well
a child on a node that refused is not there to be found, it is
all the nodes there are that a child is looked for in. The
timeout is the patience to start with, and slides: one not up yet
is given it doubled for each child started again before it was up,
one that is up for each started again while it was, or for the
:returns of its own entry if it has them, (Jobs) gives each job its
own. It is worked out now, of the timeout given now
```

### :refuse

```code
(. farm :refuse node) -> farm

a node is not asked again while this farm lasts
```

### :refused

```code
(. farm :refused) -> nodes

the nodes that could not start a child
```

### :reply

```code
(. farm :reply msg) -> :nil | val

what a kernel answers when it is asked to start a child. If it
did, the entry of that child, to keep the id in. If it could not,
the id is 0: that node is not asked again, and the child is asked
for at once of another, if there is one that has not refused
```

### :restart

```code
(. farm :restart key val) -> farm

restart task
```

