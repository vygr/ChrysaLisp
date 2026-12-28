# Task Farming in ChrysaLisp

ChrysaLisp is fundamentally designed as a distributed, message-passing, MIMD
(Multiple Instruction, Multiple Data) operating system. To take full advantage
of this architecture, the OS provides a powerful set of **Task Farming** classes
located in `lib/task/`.

These classes abstract away the complexities of deploying, monitoring, and
self-healing distributed workloads across a cluster of nodes. They empower
developers to write applications that are "formless and shapeless," seamlessly
scaling from a single core to a massive network of machines.

There are three primary Farm classes, each serving a distinct structural
topology: **`Farm`**, **`Global`**, and **`Local`**.

## 1. The `Farm` Class (Fixed-Size Distributed Pool)

**Source:** `lib/task/farm.inc`

The `Farm` class maintains a strictly defined number of worker tasks distributed
anywhere across the network. If a worker crashes, drops off the network, or
times out, the `Farm` automatically respawns it to maintain the requested pool
size. This is used for workloads where file-system locality does not matter
(e.g., pure computation).

### Constructor

```vdu
(Farm fnc_create fnc_destroy size)
```

* **`fnc_create`**: A callback to spawn a new task.

* **`fnc_destroy`**: A callback to clean up when a task dies or is retired.

* **`size`**: The exact number of tasks to maintain.

### How it operates

On initialization, the `Farm` invokes `fnc_create` `size` times. Periodically,
the application calls `(. farm :refresh timeout)`. The farm checks the
timestamps and network presence of all workers. If a worker has vanished or
exceeded the timeout, `fnc_destroy` is called, followed by `fnc_create` to heal
the pool.

```image
docs/diagrams/task_farm.cwb
```

### Double-World Examples

* **`apps/games/chess/app.lisp`**: Uses `(Farm create destroy 1)` to maintain
  exactly one resilient background chess engine task, a new farm for each
  move it is asked for.

* The demos that draw, Raymarch, Mandelbrot and the rest, were farms of this
  kind once. They are `Jobs` now, below, a queue over a `Farm`.

## 2. The `Global` Class (Node Singleton Daemon)

**Source:** `lib/task/global.inc`

The `Global` class ensures that **exactly one instance** of a task is running on
*every* known node in the ChrysaLisp network.

### Constructor

```vdu
(Global task task_mbox reply_mbox [create destroy])
```

### How it operates

Unlike `Farm` which manages a specific *number* of tasks, `Global` maps tasks
1:1 to network nodes. When `(. global :refresh timeout)` is called, it polls
`(lisp-nodes)`. On a node that is new it starts the task, and a node that has
left has its entry dropped. `:refresh` says `:t` if there is any change.

The entry of a node is an `env`, for the app to keep its own things of that
node in. `(create key node)` is called as it is made, to put them there, and
`(destroy key node)` as it goes. The library starts the child, keeps its id,
asks it and tells it to go; the app passes on what comes to its two mailboxes.

*	`(. global :launched msg)`: what came to the task mailbox. If the node could
	not start the task the answer has an id of 0 and says which node gives it: the
	entry is dropped, and that node is not asked again while this `Global` lasts.
	`(. global :refused)` is the nodes that could not. A node need not be one that
	runs Lisp, see `alien_nodes.md`.

*	`(. global :ask)`: every child that is up, and has answered the last it was
	asked, is asked again. So a slow node is asked as often as it can answer.

*	`(. global :answered msg)`: what came to the reply mailbox. It gives the
	entry of the node that said it, or `:nil` if that has gone.

*	`(. global :text)`: how many nodes, "1 node", "9 nodes".

```vdu
(+select_task (. global_tasks :launched msg))
(+select_reply
	(when (defq node (. global_tasks :answered msg))
		(update-result node (getf msg +reply_task_count))))
(+select_poll
	(mail-timeout (elem-get select +select_poll) +poll_rate 0)
	(. global_tasks :refresh +retry_timeout)
	(. global_tasks :ask))
```

The child is one call, `(node-child size fn)` of `lib/task/child.inc`. Its
answer is a structure that goes on from `+node_told`, which has the node in it,
and `fn` is given a str of that size to fill:

```vdu
(structure +reply +node_told_size
	(uint task_count))

(defun main ()
	(node-child +reply_size (lambda (reply)
		(setf-> reply (+reply_task_count (first (kernel-stats)))))))
```

Under it is `(child-loop timeout fn)`, the loop every child is in,
`(job-child)` and `(keeper-child)` too: a message a time given to `fn`, till an
empty one, or none for the timeout. A child of any other kind uses it as it is,
as `apps/tools/benchmark/child.lisp` does.

### Double-World Examples

* **`apps/system/netmon/app.lisp` & `apps/system/netspeed/app.lisp`**: These
  system monitors need to query every computer/core in the cluster. They use
  `Global` to automatically deploy a tiny reporting child task to every node. As
  new nodes boot up and join the network, they immediately appear on the monitor
  without user intervention.

## 3. The `Local` Class (File-System Bound / Local Pool)

**Source:** `lib/task/local.inc`

The `Local` class is designed to keep the pool of workers **inside the same file
system**. In a distributed OS where nodes can span physical machines, tasks that
require disk access (like compiling code or reading text files) will fail if
sent to a remote node without shared storage. `Local` restricts execution to
local resources while still offering elastic scaling.

### Constructor

```vdu
(Local fnc_create fnc_destroy [herd_max herd_init herd_growth])
```

* **`herd_max`**: Maximum number of workers allowed (default `+max_int`).

* **`herd_init`**: Initial number of workers to spawn (default `1`).

* **`herd_growth`**: How many new workers to spawn when the pool is starved
  (default `1`).

### How it operates

The herd is sized at once from this machine's nodes: `herd_init` workers plus
`herd_growth` for each node other than this one, no more than `herd_max`,
each child on a node in turn. It grows by its `:grown` method as nodes join
the machine. This creates a pool that scales up to match local hardware
capabilities without ever leaking file-dependent tasks to remote machines.

### Double-World Examples

* **`lib/task/jobs.inc` (`Jobs`)**: a queue of jobs handed out to a `Farm`
  of children, by default one for each node known, a `Local` herd on this
  machine's nodes only when size is a list `(herd_max [herd_init
  herd_growth])`. A task with nothing else to do runs one to its end with
  `(jobs-farm path units size retry_timeout on_reply [on_tries told away])`:
  the mailboxes, the loop, a `:refresh` each second, and a stop after a job
  has gone out three times.

* **`lib/task/keepers.inc` (`Keepers`)**: children that keep things of their own
  from one asking to the next, over a `Farm`. For work done again and again on the
  same things, a step of the bodies of some robots sixty times a second, where a
  job with all in it would be more message than work. Each child has the same ones
  each time and gets one message for all of them; what does not change is sent the
  once, `(blobs-pack)`. The app asks, `(:ask)`, goes on with something else, a frame
  say, and takes the answers, `(:take)`. It has the truth of all of it: what is not
  answered in time it does itself, so it goes on with no children at all.
  `apps/demos/robots/bodies.inc` is one. A round of messages to all of 8 children
  and back was 1.4 ms on an M4, whether each was 1 KB or 16, so it is how many that
  counts, not how big, 2026-12-27.

* **An app's farm lasts while its work goes on.** `(jobs-end jobs select
  task_idx reply_idx)` lets one go when the work stops, a pause, a reset,
  another way of doing the work taking over: its children are told to go and
  the two mailboxes of the app's select that it had are made new, so nothing
  late comes in. The next work makes a new farm. A child with nothing to do
  goes of its own accord, one that never had a job too: it is told whose it is
  as it comes up, `+job_hello`, and says it goes, `+job_going`. With no job
  waiting the farm starts none in its place, `(. farm :let_go key)`, till there
  is one for it, `(. farm :back n)`, as many as there are jobs for: a farm with
  nothing to do dissolves, open or not, and comes back as its work does. These
  words only make it quick. One lost costs a job the farm's patience, so a farm
  is still let go of when its work stops, not kept across a pause.

* **The CPU or the GPU, one model.** Surface, Raymarch and Mandelbrot draw
  by a farm either way: of many children on the CPU, `lib/gpu/tile.inc`, or
  of one on the GPU, `lib/gpu/shade.inc`, the same job and the same answer,
  each child writing the app's pixels in shared memory by their key. Digits
  trains so. See [`docs/ai_digest/shader_language.md`](shader_language.md),
  A pixel shader as a kernel.

* **`lib/asm/asm.inc` (The VP Assembler)**: When you run `make`, the build
  system needs to read `.vp` files and write object files to disk. Its
  `(jobs-farm)` keeps these compile jobs on the machine that actually holds
  the source code. `make docs` makes its diagrams the same way.

* **`lib/task/cmd.inc` (`pipe-farm`)**: System commands like `docs`, `imports`,
  `grep`, and `wc` use `pipe-farm`. Since these commands process local text and
  source files, it is a `(jobs-farm)` of shell commands across local cores
  that does not break on missing files on remote nodes.

---

## Controlling Task Distribution & Strategies

As a developer, you have two primary ways to influence *where* your tasks execute: **Application-Directed Placement** and **Kernel-Assisted Placement**.

### The `create` Callback Signature

To understand distribution, you must look at the `create` callback provided to
the Farms:

* **`Farm`**: `(create key val network_nodes)` - Receives a list of *all* nodes.

* **`Local`**: `(create key val worker_nodes)` - Receives a list of currently
  active *local worker* nodes.

* **`Global`**: `(create key now)` - `key` is actually the target Node ID string
  itself.

### Strategy 1: Filtering the Nodes (Application-Directed)

When a `Farm` or `Local` pool calls your `create` function, you can slice or
filter the `nodes` list before picking a destination.

`create` in `lib/task/jobs.inc` does it by the `away` a `jobs-farm` was
given: `:here` pins the child to this node, `:gui` keeps it off this
machine's desktop nodes, and `:t` or a list of nodes to avoid puts it on
the machine's other nodes, none of the list, each in turn.

### Strategy 2: ChrysaLisp "Downhill" Load Balancing (Kernel-Assisted)

You don't always need to perfectly calculate where a task should go.
ChrysaLisp's Kernel supports emergent load balancing.

When you use `+kn_call_run` in your `create` function (via `open-task` or
`open-child`), you are opting into the kernel's fluid distribution.

1. You target a node (e.g., a random node from the provided list).

2. The receiving kernel checks its own `task_count` against its neighbors.

3. If a neighbor is less loaded, the kernel forwards the *task creation request*
   to that neighbor instead of spawning it locally.

4. This repeats until the request finds a "local minimum" (a valley in the
   network load) and spawns there.

```image
docs/diagrams/task_downhill.cwb
```

Because of this, simply picking a random node:

```vdu
(elem-get nodes (random (length nodes)))
```

...is actually highly effective. The application scatters the "seeds" randomly,
and the ChrysaLisp kernel acts like gravity, rolling those seeds down into the
least-loaded pockets of the CPU cluster.

### Standard Lifecycle Management

Regardless of the strategy, a well-behaved `create` and `destroy` pair looks
like this:

```vdu
(defun create (key val nodes)
    ; 1. Pick a node (randomly, or biased)
    (defq target_node (elem-get nodes (random (length nodes))))
    ; 2. Ask the kernel to launch the child task
    (open-task "my_child_app.lisp" target_node +kn_call_run key (elem-get select +select_task)))

(defun destroy (key val)
    ; 1. If we have a tracked child, send it a termination message (empty string)
    (when (defq child (get :child val)) (mail-send child ""))
    ; 2. If the task had an active job attached, recycle the job back into our queue!
    (when (defq job (get :job val))
        (push jobs job)
        (undef val :job :timestamp)))
```

Coupled with a timer triggering `(. farm :refresh retry_timeout)`, this simple
lifecycle ensures your application scales elegantly, respects file-system
boundaries when needed, and survives node failures seamlessly.