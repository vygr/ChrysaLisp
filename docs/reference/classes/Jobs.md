# Jobs

```image
docs/reference/classes/Jobs.cwb
```

```code
(Jobs path task_mbox reply_mbox [size away]) -> jobs

children of the task at path, a node's worth of them if no size is
given, on any of the nodes. A size that is a list, (herd_max
[herd_init herd_growth]), is a herd on the nodes of this machine,
those that share its file system, as (Local) has it. They are
started at once.

With away the children are kept off this node, if this machine has
another. A child whose job is one long call of native code, with no
task switch in it, holds up everything else on its node while it
runs, and on the node of the app that is the app itself, its mail to
the other children and from them, and the GUI if it is there.

With an away that is a list of nodes they are kept off those too, if
this machine has others still: a child that works flat out, kept off
the node of another child that must be quick, the Motion demo's scout.

With an away of :here they are kept on this node, and no other: a
child that has the GPU do its work, and draws where the GUI of this
node shows it, lib/gpu/tris.inc.

With an away of :gui they are on the nodes but those of this machine
that show a desktop, and this one, if there are others, each in turn:
of the mesh, or of this machine for a herd: work that runs flat out for
long, a training, kept from the node a user is at, so its apps keep
their pace, and from the farm's own, its mail and what else it runs.
```

### :add

```code
(. jobs :add jobs) -> jobs

more jobs for the queue, the last of them is the first to go
```

### :again

```code
(. jobs :again) -> (given_again up_misses)

how much this farm has had to do again: the jobs given out again,
and the children started again before they were up. Each is a
patience to start with that was too short for this machine
```

### :answered

```code
(. jobs :answered msg) -> :nil | num

a job is done, msg is what came to the reply mailbox. How many
are still not answered is the result. :nil if the answer is
from a child that has since been started again, its job went
back on the queue and the answer is to be left alone.
```

### :cannot

```code
(. jobs :cannot msg) -> jobs

a child can not do this work where it is, msg its answer. Its job
goes back on the queue, not counted as tried, its node is not asked
again while this farm lasts, and it is started again on another.
Only the fast path: without this word (:refresh) does the same for
the job and the child when its time is up
```

### :clear

```code
(. jobs :clear) -> jobs

the queue is emptied, the jobs the children have now are left
to finish and are all that is out
```

### :close

```code
(. jobs :close) -> jobs

every child is told to go
```

### :failed

```code
(. jobs :failed msg) -> :nil | num

as (:answered), for a job that went wrong. It is not put back
on the queue, and its child is started again.
```

### :give

```code
(. jobs :give key val) -> jobs

the next job on the queue to that child, if there is one
```

### :heard

```code
(. jobs :heard job) -> jobs

the child that has this job has been heard from: its time
starts again, so it is started again only when it has said
nothing for the timeout, not when it is slow
```

### :job

```code
(. jobs :job msg) -> :nil | job

the job an answer is to, msg is what came to the reply mailbox,
asked before it is passed to (:answered). :nil if the answer
is from a child that has since been started again, or is a child
saying it has gone, and then what it had is put back on the queue
```

### :launched

```code
(. jobs :launched msg) -> jobs

a child has started, msg is what came to the task mailbox
one that was not started has no id to send a job to. The farm
leaves the node that could not, and asks for the child of another
```

### :order

```code
(. jobs :order fnc) -> jobs

the jobs not yet given to a child put in order, (fnc job) -> num of
each, the least the first to go: for work whose worth changes as it
waits, the chunks of a world nearest where the eye is now. However
many are asked for at once, a child that comes free takes the one
most wanted then
```

### :out

```code
(. jobs :out) -> num

how many jobs are not yet answered
```

### :refresh

```code
(. jobs :refresh [timeout]) -> :t | :nil

start again any child that has gone, or has had its job for
longer than its patience: the timeout is the patience to start
with, and it slides from there, see the top of this file
```

### :reply_to

```code
(. jobs :reply_to reply_mbox) -> jobs

answers are to come to another mailbox from now on. The queue is
emptied, and the jobs that are out are forgotten, each child is
as one with nothing to do. Their answers go to the old mailbox,
and when that has been let go of they go nowhere: nothing that is
late can come in, and nothing has to be looked at to see if it is
```

### :restart

```code
(. jobs :restart) -> jobs

every child is started again, and the queue is emptied. A child
with nothing to do for a while has gone, and one part way
through a job that is no longer wanted is told to stop.
```

### :size

```code
(. jobs :size) -> num

how many children there are, those gone for want of work and not
started again yet among them: how many its work is for
```

### :tries

```code
(. jobs :tries) -> num

the most times any one job has been put back on the queue, its
child gone or too long over it. A job that no child can do, or
a child that can not start, shows as this going up and up.
```

