# :sys_task

```image
docs/reference/vp_classes/sys_task.cwb
```

## Lisp Bindings

### (task-apps?) -> :t | :nil

### (task-count bias) -> count

### (task-flags) -> flags

### (task-mbox) -> netid

### (task-priority band) -> :t

### (task-sleep usec) -> :t

### (task-slice)

## VP methods

### :callback -> sys/task/callback

```code
inputs
:r0 = user data address (ptr)
:r1 = callback address (ptr)
trashes
:r0-:r14, :d0-:d15
```

### :count -> sys/task/count

```code
inputs
:r0 = task count bias (int)
outputs
:r0 = new task count (int)
trashes
:r0-:r2
```

### :defer -> sys/task/defer

```code
inputs
:r0 = task control node to defer to (ptr)
:r1 = its band if it is the apps' or the background's, else 0 (uint)
trashes
:r0-:r14, :d0-:d15
info
restore task
the task deferred to runs before this comes back, so whoever calls
has nothing left in a register, whatever these few instructions use.
The time of the turn before, to now, is charged to its band, if the
apps' or the background's, as the kernel shares the node between
them by time: one clock read a turn for the slice and the share
```

### :dump -> sys/task/dump

```code
inputs
none
outputs
none
trashes
:r0-:r14, :d0-:d15
```

### :mailbox -> sys/task/mailbox

```code
outputs
:r0-:r2 = current ID (net_id)
trashes
:r0-:r2
```

### :restore -> sys/task/restore

```code
inputs
none
outputs
none
trashes
:r0-:r14, :d0-:d15
info
restore next ready task
```

### :resume -> sys/task/resume

```code
inputs
:r0 = task control node to resume (ptr)
outputs
:r0 = task control node to resume (ptr)
trashes
:r1-:r2
```

### :set_priority -> sys/task/set_priority

```code
inputs
:r0 = priority (uint)
trashes
:r0-:r4
```

### :sleep -> sys/task/sleep

```code
inputs
:r0 = time delay in usec (long)
trashes
:r0, :d0-:d15
info
0 for yield
```

### :slice -> sys/task/slice

```code
trashes
:r0-:r2, :d0-:d15
```

### :stack -> sys/task/stack

```code
inputs
none
outputs
none
trashes
none
```

### :stacks -> sys/task/stacks

```code
outputs
:r0 = deepest stack any task but the kernel has used, by its canary (uint)
trashes
:r0-:r9
```

### :start -> sys/task/start

```code
inputs
:r0 = new task func pointer (ptr)
outputs
:r0 = new task control block (ptr)
:r1 = new task mailbox address (ptr)
:r2-:r4 = new task ID (net_id)
trashes
:r0-:r6, :d0-:d15
```

### :statics_init -> sys/task/statics_init

```code
info
init task statics
trashes
:r0-:r2
```

### :stop -> sys/task/stop

```code
trashes
:r0-:r14, :d0-:d15
info
stop current task, switch to next task
```

### :suspend -> sys/task/suspend

```code
trashes
:r0-:r14, :d0-:d15
info
suspend current task, switch to next task
```

### :task_callback -> class/obj/null

### :timer -> sys/task/timer

```code
outputs
:r0 = current time (long)
trashes
:r0-:r7, :d0-:d15
info
resume tasks ready to run.
mail mailboxes on timeouts.
```

### :wake_links -> sys/task/wake_links

```code
trashes
:r0-:r3
info
resume any links that are asleep
```

