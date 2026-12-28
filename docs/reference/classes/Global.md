# Global

```image
docs/reference/classes/Global.cwb
```

## Fmap

```code
(Global task task_mbox reply_mbox [create destroy]) -> global

a child on every node there is, of the task, a file or what
(source-task) gives, whose loop is (node-child). The app passes what
comes to the two mailboxes on, to (:launched) and (:answered), calls
(:refresh) now and then, and (:ask) as often as it would hear.

The entry of a node is an env, for the app to keep its own things of
that node in: (create key node) is called as it is made, and
(destroy key node) as it goes. :child is the child's id, once it is
up, and :timestamp when it was last heard of.

the nodes that were asked for a task and could not start it. They are
not asked again: a node need not be one that runs what it is sent, see
docs/ai_digest/alien_nodes.md
and how many times the task of each node has been started again for
its time being up: each doubles how long the next is given, so a slow
node is given the time it needs, never started again for ever
```

### :answered

```code
(. global :answered msg) -> :nil | node

what a child has said, a +node_told and the app's own. The entry of
its node, :nil if that has gone, and it may be asked again
```

### :ask

```code
(. global :ask) -> global

every child that is up, and has answered the last it was asked, is
asked again
```

### :close

```code
(. global :close) -> global

close tasks
```

### :launched

```code
(. global :launched msg) -> :nil | node

what a kernel answers when it is asked to start the task of a
node. If it did, the entry of that node, its child now one to be
asked. If it could not, the id is 0, the entry is destroyed, and
that node is not asked again
```

### :refresh

```code
(. global :refresh [timeout]) -> :t | :nil

scan known nodes and update node map, :t if it is not what it was at
the last of these
merge local node to bypass eventual consistency UI lag. The
timeout is the patience to start with, doubled for each time the
task of that node has been started again for its time being up
```

### :refused

```code
(. global :refused) -> nodes

the nodes that could not start the task
```

### :text

```code
(. global :text) -> str

how many nodes it is on, to be read
```

