# Evidence, Not Faith: Benchmarking ChrysaLisp

ChrysaLisp makes a series of claims that can seem extraordinary to those
accustomed to traditional operating systems: sub-second full system rebuilds,
seamless cross-platform compilation, and extreme efficiency on hardware ranging
from high-end laptops to low-power single-board computers.

These are not aspirations; they are the measured results of a system designed
from first principles. This document presents the concrete evidence for these
claims, derived directly from the system's own build and diagnostic tools.

## The Anatomy of a 50ms Build: What Actually Happens

When a benchmark reports an entire operating system rebuild in **0.051 seconds
(51 ms)** on an Apple Silicon M4 Max processor booted with 16 VP nodes, one
for each of its processors, which is what `./run_tui.sh -n 0` gives, it is
natural to assume it is merely compiling a few differential modules using a
pre-warmed, monolithic compiler cached in memory. That is the figure of
2026-12-16, of 1,328 functions; it was 43 ms on the evening of 2026-11-24,
of 1,240, 41 ms that morning, of 1,192, 39 ms on 2026-11-11, of 1,067,
53 ms on 2026-10-06 and 70 ms before that, and how it has gone is below.

In ChrysaLisp, that is not what happens. Every build cycle executes a complete,
cold, and hermetic lifecycle across a shared-nothing cluster:

```image
docs/diagrams/build_cycle.cwb
```

### 1. Phase 1: Synthesizing 20 Independent Toolchains Across 16 Nodes

Before the build command executes, **no assembler, compiler, or code generator
exists in memory on any node**. Because ChrysaLisp uses a strictly isolated,
task-centric memory model across its nodes:

* **20 Task-Isolated Syntheses:** The make pipeline (`lib/asm/asm.inc`) uses
  `lib/task/local.inc` to spawn a herd of worker tasks (`lib/asm/asm.lisp`)
  across the 16 VP nodes: one worker, and three more for each node beyond
  the first, to no more than 20, so 10 on a Pi 4's 4 nodes and 20 here.
  Each worker sets up its compiler before its first file, about 8 ms of CPU
  on the M4. One worker a node left some nodes with none, a child asked of
  a node moves on if a neighbour has fewer tasks, and a worker waiting for
  its next job has nothing to do. On a few nodes the spare workers are
  worth a quarter of a build; on 16 they make no difference, and twice as
  many is slower.

* **Biggest First:** The files are queued by size, the biggest given out
  first, so the small ones fill in at the end and the workers all finish
  within a couple of ms of each other.

* **Task-Local `within-compile-env` Environments:** While worker tasks share the
  root environment of their host node, the compilation environment is scoped per
  task. Each of the 20 worker tasks enters its own `(within-compile-env ...)`
  block, independently synthesizing its own private compiler environment from
  scratch in parallel, once.

* **Zero-State Bootstrapping:** In the first fraction of a millisecond, each
  worker task evaluates `lib/asm/`, macro generators (`def-class`, `def-method`,
  `assign`), and register allocation tables.

* **RAM-Native Toolchains:** Within milliseconds, 20 complete, fully
  functional native assembly engines are live in RAM across the 16-node
  cluster.

### 2. Phase 2: Distributed Parallel Execution Across 20 Worker Tasks

Once the 20 worker tasks across the 16 nodes have independently synthesized
their toolchains, the build workload is dynamically distributed:

* **16 Host OS Processes:** The host kernel (macOS) actively schedules and
  context-switches 16 separate host processes across its performance and
  efficiency cores, hosting the cooperative task scheduler within each VP node.

* **Dynamic Herd Dispatch:** The master build coordinator dispatches jobs to the
  worker task herd using mailbox messages, dynamically load-balancing work units
  as worker tasks finish chunks and report back.

* **Giving Way:** A worker gives way after each function, so the links of
  its node and the coordinator, if it is there, are not kept waiting for
  the length of a file.

* **Inter-Node Shared Memory Links (`sys_link`):** Dual-channel circular ring
  buffers (`lk_shmem`) coordinate communication, negotiate channel ownership,
  and synchronize status words (`lk_chan_status_frag`, `ping`, `skip`).

* **Decentralized Load Balancing (`+kn_call_run`):** Child task creation
  requests flow "downhill" across the network like water, seeking nodes with
  lower task counts to spawn new workers.

* **Zero GC Pauses & Deterministic Timing:** Memory allocations hit
  pre-allocated fixed-size heap cell buckets with immediate reference counting,
  completely eliminating tracing garbage collection stalls.

* **Linkerless Image Packaging:** Relative symbolic offsets are calculated and
  packaged into the final boot image without a traditional linker stage.

### 3. Phase 3: Total Teardown and Memory Reclamation

As soon as all compilation jobs finish and each worker task exits:

* **Complete Toolchain Destruction:** Each worker task exits its
  `(within-compile-env ...)` block and terminates, destroying all local symbols,
  macro tables and code-generation environments.

* **Immediate Heap Reclamation:** All ASTs, intermediate strings, and parser
  structures are dereferenced, and memory cells are returned to the allocator
  via `:sys_mem :collect`.

* **No Lingering State:** The 20 toolchain instances **do not remain cached in
  memory** between build cycles. The next run begins again from absolute zero.

## The Benchmarks: Multi-Platform Build Analysis

The following benchmarks were last re-measured on the evening of
2026-11-24, with the raw kinds in (`:bytes`, `:shorts`, `:ints`), from the TUI, on three machines, each with one node for each
processor, three runs of each, by `cl_bench.sh` on each. Nothing else of
ChrysaLisp was up: each machine's standing member of the mesh was closed
for the runs, its links poll, and each session was alone,
`./run_tui.sh -n 0 -u Test -a`, not joined to the mesh. A joined session
links to the members of the other machines, and that is 0.02 seconds of a
`make all platforms` on the M4. Till 2026-11-10 the member was left up and
idle beside them.

**The M4 moves between sessions, and its figures here are what it gave.**
The same code, the raw kinds, gave 0.264 to 0.266 seconds for `make test`
on one node in the afternoon of that day and 0.271 to 0.276 in the
evening, the tree and a copy of it alternated giving the same; `make all
platforms` is 0.063 to 0.066 in some sessions and 0.074 to 0.078 in
others, whatever the code. Other programs running, and Spotlight indexing
new files, `mds` at 121% of a core and six workers at 13 to 15% after a
copy of the tree was made, were found to slow a run, and were out of the
evening's: the tree is kept from Spotlight since. With those out, and on
mains, with no thermal warning, no swap and the machine idle, the 3%
between the afternoon and the evening was not found. So what a change
costs is taken by A against B in the same hour, alternated, and not from
two sessions: the raw kinds that way were 1 to 2% on `make test`.

* An Apple MacBook Pro with an Apple M4 Max processor, 16 nodes.

* An Apple MacBook Pro of 2018 with an Intel i9-8950HK processor, 12 nodes.
  On 2026-11-11 a second user was signed on to it, on 2026-11-24 none.

* A Raspberry Pi 4, 4 nodes.

Under each is how it has come down.

### Test 1: Native Compilation & Distributed Lifecycle (The Baseline)

This test measures the complete, cold lifecycle: synthesizing the independent
toolchains, compiling all source modules, linking the complete OS, and tearing
down all compiler environments.

* **Command:** `make test`

* **Action:** The Lisp application `cmd/make.lisp` executes repeated cold
  rebuild cycles, and reports the mean, the best and the worst.

| Machine | Nodes | Mean | Best | Worst | On one node, mean |
|---|---|---|---|---|---|
| Apple M4 Max | 16 | 0.051 to 0.052 | 0.046 to 0.049 | 0.055 to 0.056 | 0.325 to 0.327 |
| Intel i9-8950HK | 12 | 0.176 to 0.181 | 0.157 to 0.166 | 0.187 to 0.200 | 0.699 to 0.706 |
| Raspberry Pi 4 | 4 | 1.24 to 1.32 | 1.15 to 1.21 | 1.30 to 1.54 | 3.52 to 3.53 |

All times are seconds, of 1,328 functions, on 2026-12-16.

* **Evidence:** On the M4 the best and worst cycle of a run are within 6 to
  10 ms of each other, with no GC pause spikes, allocator fragmentation, or
  JIT de-optimization penalties behind them. At ~50ms, the system can execute
  this complete birth-to-death compilation cycle **20 times per second**. On
  one node, one core, it does so 3 times a second. A Raspberry Pi 4 builds
  the whole system from source in a second and a third.

How the mean has come down, seconds:

| When | M4, 16 nodes | M4, one node | i9, 12 nodes | i9, one node | Pi 4, 4 nodes | Pi 4, one node | What had changed |
|---|---|---|---|---|---|---|---|
| Till 2026-10-03 | 0.070, on 20 | | | | | | |
| 2026-10-06 | 0.052 to 0.055 | 0.340 | 0.170 to 0.190 | 0.757 | 1.28 to 1.45 | 3.74 | The Lisp engine, see [`till_the_pips_squeak.md`](till_the_pips_squeak.md) |
| 2026-10-22 | 0.052 to 0.054 | 0.362 to 0.373 | | | | | More source, 142 files; a worker a node, a translation that stops early, a save that does not truncate |
| 2026-11-10 | 0.039 to 0.042 | 0.234 to 0.235 | 0.140 to 0.176 | 0.512 to 0.517 | 0.96 to 1.08 | 2.42 to 2.58 | vpx gone, no pass over a frame, functions written by hand |
| 2026-11-11 | 0.038 to 0.040 | 0.241 to 0.243 | 0.143 to 0.147 | 0.519 to 0.523 | 0.93 to 0.94 | 2.51 to 2.80 | The make by content and as one farm; a herd of more workers than nodes where they are few |
| 2026-11-24, morning | 0.041 | 0.260 to 0.261 | 0.149 to 0.157 | 0.574 to 0.582 | 0.97 to 0.99 | 2.71 to 2.76 | More source: 1,192 functions, 1,067 before |
| 2026-11-24, evening | 0.042 to 0.044 | 0.274 to 0.276 | 0.163 to 0.168 | 0.584 to 0.589 | 1.00 to 1.01 | 2.75 to 2.88 | The raw kinds, 48 functions more; and the M4 of the evening, see above |
| 2026-12-16 | 0.051 to 0.052 | 0.325 to 0.327 | 0.176 to 0.181 | 0.699 to 0.706 | 1.24 to 1.32 | 3.52 to 3.53 | More source: 1,328 functions, 1,240 before |

What changed for each record:

* **2026-10-06, the Lisp engine.** The evaluator, the binding of a lambda's
  args, the environments and the iterators, see
  [`till_the_pips_squeak.md`](till_the_pips_squeak.md). The assembler is a
  Lisp program, so a quicker Lisp is a quicker build.

* **2026-10-22, the build itself.** The source had grown and the build
  with it, to 0.074 seconds. One worker for each node with the biggest
  file given out first, where there had been 28 workers for 16 nodes; a
  translation that stops as soon as a pass leaves every label where it
  was; and a save that writes over a file and cuts it to its length,
  where truncating it first made the nodes wait on each other. The same
  day the VP of every function was made the same on every platform, so a
  source file is compiled to VP once, kept, and translated for each
  platform: that is the record of Test 2.

* **2026-11-10, the source and not a pass.** vpx, the expression
  compiler, had gone, and every function was written as plain VP. The
  pass that kept the slots of a frame in registers was measured and taken
  out: it was a sixth of a build, and of 1,074 functions it changed 42,
  for 217 stack loads and 74 stores less and 375 register copies more. 31
  of those were written by hand to hold their values in registers, and
  are 1,770 instructions with 155 stack loads, where the pass had them at
  2,020 and 198. Loads and stores were put in the order of the memory in
  the source where that makes pairs, 39 more on arm64. An ordering sort
  inside `(assign)` was measured too, 3 to 4% of a build, and not kept.
  `till_the_pips_squeak.md` has what was tried.

* **2026-11-11, the make, and not this figure.** `make test` is the cold
  cycle, every file assembled and nothing kept, so a make that keeps what
  it has made does not show in it: the work is what it was, and so is the
  time on 16 nodes and on 12. What the herd's spare workers are worth
  shows where the nodes are few. On the M4 held to 4 nodes the mean went
  from 0.119 to 0.089, on 8 from 0.070 to 0.055, on 12 from 0.051 to
  0.043, and on 19 it stayed at 0.037. The figures above were taken with
  the standing member closed, those of 2026-11-10 with it up.
  `till_the_pips_squeak.md` has what was tried.

* **2026-11-24, more source.** 125 functions more, 12%: the floats and
  doubles of 7.8 and their natives, `:buf`, `:entry`, the kernels of
  `lib/nn` and `lib/math`, the SVG path tokenizer, the apps' VP, and what
  grew inside the files there were. The work grew by 12% and the time by
  about 5% on many nodes and 5 to 11% on one: a function costs what it did
  or a little less.

* **2026-11-24, evening, the raw kinds.** Arrays of 1, 2 and 4 bytes an
  element, their storage made by width from the one source `:array`'s is,
  48 functions more, 1,240. Taken against the tree in the same hour, the
  two alternated on the M4, `make test` was 1 to 2% more, the work of the
  three classes' files. Between that hour and the evening the M4 gave 3%
  more for the same code, which is not the raw kinds; the i9 and the Pi,
  taken in one session each, 1 to 7% and 1 to 4%.

* **2026-12-16, more source.** 88 functions more, 7%, and more in the
  files there were: the natives of the physics and mesh libraries, of
  `lib/math` and `sys/math`, of the canvas, of SQLite and the regexp, and
  more methods of the floats and doubles. A build on one node is 18 to
  28% more. In the same weeks the
  maps the assembler looks every symbol up in were given a mask for a
  divide, a scope of buckets for each function, one search in line and,
  on the x86_64, code no branch of which lies on a 32 byte boundary:
  [`till_the_pips_squeak.md`](till_the_pips_squeak.md), section 14, has
  each against the tree before it, 2% a time on one node.

On 2026-12-16 each machine ran `tests -a` on its own build: 252 modules and
11,632 tests on each, none failed, in 343 seconds on the M4, 372 on the i9
and 781 on the Pi. On the evening of 2026-11-24 it was 202 modules and 9,422
tests, in 298 seconds on the M4, 315 on the i9 and 537 on the Pi. That
morning it was 201 modules and 9,318 tests, in 297, 313 and 514; on
2026-11-10, 187 modules and 8,255, in 286, 289 and 493.

### Test 2: Multi-Platform Simultaneous Cross-Compilation (Throughput)

This test measures the time to make the native code of the whole system for
six different target architectures at once.

* **Command:** `make all platforms | time`

* **Action:** Makes the code of every function, 1,328 of them, for
  `x86_64/AMD64`, `x86_64/WIN64`, `arm64/ARM64`, `riscv64/RISCV64`,
  `la64/LA64`, and `vp64/VP64`: 7,968 files. Since 2026-11-11 it is made
  from the VP that is kept. The VP of a function is the same for every
  platform, a source file is assembled to it only when the file or
  something it includes has changed, and `all` makes all the code again
  whether it has or not. Till then the command assembled the source first:
  that part is Test 1.

| Machine | Nodes | Result | With the six boot images, `make all platforms boot` |
|---|---|---|---|
| Apple M4 Max | 16 | 0.075 to 0.082 seconds | 0.109 to 0.120 |
| Intel i9-8950HK | 12 | 0.206 to 0.228 seconds | 0.236 to 0.251 |
| Raspberry Pi 4 | 4 | 0.63 to 0.67 seconds | 0.77 to 1.92 |

Those are of 2026-12-16. Till that day a make that lists every folder of
the tree, as `all` does, listed what the demos keep under `cache/` as
well, 19,000 files on the M4 by then, and was 0.133 to 0.141 seconds
there for this command, and 0.075 to 0.084 once it listed only the
folders named to hold source, `+source_roots` of `class/lisp/root.inc`.
The figures of 2026-11-24 were taken before there was a `cache/`.

On the evening of 2026-11-24 the M4's 0.077 was its slow mode, see above:
that morning it was 0.065 to 0.066 with 1,192 functions, and in the
afternoon the same code as the evening's gave 0.063 in one run of three. The
first run of each machine's three was slower: 0.211 on the M4, 0.247 on the
i9, 0.49 on the Pi; in the morning 0.196, 0.216 and 2.72. Some later runs
are too, and by a step, not a spread: of 43 runs of the M4's `make all
platforms boot`, alone or joined, 8 were 0.22 to 0.25 and the rest 0.085 to
0.145; of 10 of `make all platforms` alone, the first three after a pause
were 0.16 to 0.25. One of the Pi's was 1.14 in the morning, one 2.38 in the
evening. Spotlight was busiest in fast runs of these; what it is was not
found. `make test`, which keeps nothing, has none.

* **Evidence:** The code of the entire operating system is made for six
  architectures in about 80 ms on the M4. Two thirds of that is the
  saving of the 7,968 files.

How it has come down, seconds:

| When | M4, 16 nodes | i9, 12 nodes | Pi 4, 4 nodes | What had changed |
|---|---|---|---|---|
| 2026-10-06 | 0.32 to 0.37 | 1.18 to 1.22 | 7.6 and 9.0 | Every platform compiled from source |
| 2026-10-22 | 0.21 to 0.25, on 19 | | | The source compiled to VP once and translated six times |
| 2026-11-10 | 0.17 to 0.21 | 0.43 to 0.51 | 1.48 to 1.57 | As Test 1 |
| 2026-11-11 | 0.063 to 0.068 | 0.135 to 0.172 | 0.40 to 0.51 | The VP is kept and not assembled again; one farm, where each platform had a herd of its own, one after another, and each read the file again |
| 2026-11-24, morning | 0.065 to 0.066 | 0.149 to 0.157 | 0.43 to 0.46 | 1,192 functions, 1,067 before |
| 2026-11-24, evening | 0.077 | 0.159 to 0.161 | 0.44 to 0.49 | The raw kinds, 1,240 functions; the M4 in its slow mode |
| 2026-12-16 | 0.075 to 0.082 | 0.206 to 0.228 | 0.63 to 0.67 | 1,328 functions; only the folders of source listed |

### Test 2a: A Make With Little To Do

What a make costs when it is not forced: it keys every source file by its
content and all it includes, and makes only what is not as its key says.

* **Commands:** `make | time` and `make platforms boot | time`, with nothing
  changed, and after one function of `class/num/class.vp` was changed.

| Machine | Nodes | `make`, nothing to do | `make`, one function changed | `make platforms boot`, nothing to do | `make platforms boot`, one function changed |
|---|---|---|---|---|---|
| Apple M4 Max | 16 | 0.005 to 0.006 | 0.016 to 0.019 | 0.008 to 0.010 | 0.046 to 0.051 |
| Intel i9-8950HK | 12 | 0.012 to 0.014 | 0.037 to 0.040 | 0.019 to 0.021 | 0.083 to 0.093 |
| Raspberry Pi 4 | 4 | 0.033 | 0.11 to 0.13 | 0.062 | 0.19 to 0.27 |

All times are seconds, measured on 2026-12-16; on the evening of 2026-11-24
the M4's were 0.005 to 0.007, 0.016 to 0.018, 0.008 to 0.009 and 0.039 to
0.041, that morning 0.006 to 0.007, 0.016 to 0.017, 0.008 to 0.009 and they
were 0.006 to 0.007, 0.016 to 0.017, 0.008 to 0.009 and 0.036 to 0.040, and
on 2026-11-11 0.004 to 0.006, 0.015 to 0.018, 0.008 to 0.009 and 0.038 to
0.045. The change is `(vp-cpy-cr 0 tmp)` put into `:num :hash` before `tmp`
is first written, so its VP and code are new and what it does is not. The
file is one that every boot image holds, so the last column is its code for
six platforms and six boot images. On the morning of 2026-11-11, before the
make went by content, the M4 on 19 nodes took 0.015 to find it had nothing
to do, 0.204 for `make platforms boot` with nothing to do and 0.254 after
one file was touched.

### Test 3: The Bootstrap Install (The Portability Test)

This test measures the system's ability to bootstrap a native build from scratch
while running entirely inside the portable C++ software emulator.

* **Command:** `make install`

* **Action:** Launches the **emulated VP64** environment, on one emulated node
  for each processor, and invokes `make all boot` to construct a fully native
  boot image from source, then `make apps` for the apps that have code of
  their own. The installer reports the time of each.

| Machine | Nodes | `make all boot` | `make apps` |
|---|---|---|---|
| Apple M4 Max | 16 | 1.71 to 1.78 seconds | 0.40 to 0.44 |
| Intel i9-8950HK | 12 | 4.80 to 5.27 seconds | 0.78 to 1.20 |
| Raspberry Pi 4 | 4 | 36.3 to 37.1 seconds | 5.1 to 6.7 |

Each run, on 2026-12-16, was from a copy of the tree with only the host
program and the unpacked `snapshot.zip` under `obj/`. The native image
each install built was the size of its tree's own every time, 74,020
bytes on the M4 and the Pi, 85,132 on the i9. The snapshot is the one
made with the code alignment of each CPU, 185,489 bytes; an install from
the one before stops at the first function made with it.

* **Evidence:** Even when executing inside a portable C++ software emulator,
  ChrysaLisp can compile and link its entire native environment in under
  two seconds on an M4 laptop, and in under 40 seconds on a low-power
  Raspberry Pi 4.

How it has gone, seconds:

| When | M4, 16 nodes | i9, 12 nodes | Pi 4, 4 nodes | What had changed |
|---|---|---|---|---|
| 2026-10-06 | 1.13 to 1.19 | 3.42 to 3.51 | 23.8 and 24.0 | |
| 2026-11-10 | 1.32 to 1.34 | 3.04 to 3.45 | 15.2 to 15.9 | The VP64 image is of the one normal build, with its checks, and carries every translator; the install makes the VP once and translates it |
| 2026-11-11, `make all boot` | 1.07 to 1.30 | 4.00 to 4.27 | 25.0 to 29.5 | See below |
| 2026-11-11, `make apps` | 0.61 to 0.65 | 1.50 to 1.64 | 6.4 to 10.3 | It makes the apps that have changed, where it made every one whatever |
| 2026-11-24, `make all boot` | 1.20 to 1.32 | 3.94 to 4.10 | 30.2 to 30.6 | 1,192 functions, 1,067 before |
| 2026-11-24, `make apps` | 0.32 to 0.33 | 0.78 to 0.83 | 4.6 to 5.5 | Half what it was, not looked into |
| 2026-11-24, evening, `make all boot` | 1.22 to 1.29 | 4.22 to 4.32 | 30.6 to 32.6 | The raw kinds, a new snapshot |
| 2026-11-24, evening, `make apps` | 0.31 to 0.33 | 0.77 to 0.82 | 5.8 to 6.5 | |
| 2026-12-16, `make all boot` | 1.71 to 1.78 | 4.80 to 5.27 | 36.3 to 37.1 | 1,328 functions, and an emulator image of 308,196 bytes, 270,780 before |
| 2026-12-16, `make apps` | 0.40 to 0.44 | 0.78 to 1.20 | 5.1 to 6.7 | |

**The rows till 2026-11-10 are of the second step, not the first.** The
installer prints two times, and the last was the one read: `make apps`,
which then made all the code again. It was taken for the install. Timed
again on the tree of 2026-11-10, the i9 was 4.14 to 4.40 seconds for
`make all boot` and 2.93 to 3.28 for `make apps`, the Pi 28.4 to 28.5 and
13.8 to 15.5. So the first step is about where it was, and the second has
halved. On the Pi the first step was 28.5 seconds or 37.5 by whether three
of its four nodes had a worker or two, and with a herd of ten is 25.0 to
29.5.

What changed for the record of 2026-11-10: two things, one each way. Since
2026-10-26 there is one build mode, the normal one with its checks, and
the VP64 image an install runs is of it, where it was a release build with
none. That costs an install, and was chosen: it is one base every machine
is tested on, and release mode was not winning enough on the native
systems to keep a second one. Against it, the install now makes the VP
once and translates it, with the translators the image carries. The Pi
comes out a third quicker and the i9 a little; the M4, which had the least
to gain from the second, is 0.15 to 0.2 seconds slower.

## Compact Boot Images: L1 Cache Residence

ChrysaLisp's "linkerless" direct-offset architecture produces self-contained,
minimal `boot_image` binaries across all supported architectures. Bytes,
the same to the byte on each of the three machines that made them:

| Image | 2026-10-06 | 2026-10-11 | 2026-10-21 | 2026-10-21 | 2026-11-10 | 2026-11-24 | 2026-11-24, evening | 2026-12-16 |
|---|---|---|---|---|---|---|---|---|
| What it holds | Every function | Every function | Every function | What an install needs | See below | See below | See below | See below |
| `vp64/VP64` | 160,764 | 178,004 | 217,308 | 129,844 | 243,372 | 261,940 | 270,780 | **308,196** |
| `x86_64/AMD64` | 218,524 | 242,380 | 303,908 | 173,900 | 68,588 | 69,844 | 69,852 | **85,132** |
| `x86_64/WIN64` | 219,076 | 242,956 | 304,532 | 174,108 | 68,172 | 69,428 | 69,436 | **84,716** |
| `arm64/ARM64` | 233,164 | 255,868 | 312,732 | 187,940 | 71,444 | 72,900 | 72,908 | **74,020** |
| `riscv64/RISCV64` | 270,540 | 298,036 | 360,684 | 218,556 | 76,756 | 78,500 | 78,508 | **79,540** |
| `la64/LA64` | 270,108 | 297,156 | 359,460 | 218,052 | 76,300 | 78,044 | 78,052 | **79,060** |

On 2026-12-16 the two images of the x86_64, one CPU and two ABIs, are
15 KB more and the other native images 1 KB: on that CPU a function
begins on 32 bytes and no jump, call or return lies across or ends on a
32 byte boundary, kept off it by no-ops, see
[`till_the_pips_squeak.md`](till_the_pips_squeak.md), section 14.

The VP64 image of the evening of 2026-11-24 is 8,840 bytes more, of the three raw kinds it
holds as it holds every function of `class/`; a native one 8 bytes, the
three new symbols.

With every function in them the images grew as the system did: the
network, the whiteboard's set logic of polygons and the crypto of the mesh
by 2026-10-11, then the native kernels that libraries reach by `ffi`, for
media, crypto, images, maths and streams. On 2026-10-21 they were cut to
what an install needs, 773 functions of the 1,027 there were, the rest
bound from their files as they are asked for, see the next section. Since
release 7.5 a native image holds the loader, the kernel and what they
call, and no more; the VP64 image holds what an install needs before it
has built anything, and carries the translators of every platform, so it
is the big one.

The three link register targets include call fusion, see `lib/trans/trans.inc`
and `lib/trans/arm64.vp`: it makes their images 2.4% smaller on ARM64 and
4.2% on RISCV64 and LA64, and costs a build and an install nothing that
can be measured.

Because a native system image is from 69 to 79 KB, it fits entirely
inside the L1/L2 instruction and data caches of modern CPU cores. The CPU rarely
stalls on main memory access during core execution, resulting in near-zero memory
bus latency.

## The Image Is A Choice: Any Function Can Be Bound When It Is First Needed

The boot image is not a linked program. It is a list of functions laid end
to end, each with the paths of the functions it calls, `sys/mem/alloc`,
`class/str/create`, and the loader, `sys/load/`, turns those paths into
addresses. A function that is in the image is found there. One that is not
is read from its own file, `obj/<cpu>/<abi>/<path>`, into the same blocks
of memory, the first time anything asks for it, and what it calls is bound
the same way in turn. It is how the functions of an application under
`apps/` have always arrived, they are never in the image.

So what is in an image is what was chosen to be bound ahead of time, and
nothing more than that. On the evening of 2026-11-24, of the 1,240
functions there are outside `apps/`, 1,192 that morning, 1,061 on
2026-11-10:

| Image | Functions | Bytes | What it holds |
|---|---|---|---|
| A native one, `arm64/ARM64` | 243, 237 on 2026-11-10 | 72,908 | The loader, the kernel and what they call, the translator of its own CPU among them |
| The VP64 one, as a make of it gives | 963, 915 that morning, 797 on 2026-11-10 | 270,780 | What an install binds before it has built anything, and the translator of every CPU |

**A native image holds only what starts the system.** It is made by an
install, after the rest has been built, so the files are there to bind
from. The GUI, the services, the codecs and most of the class library are
not in it.

**It runs.** `tests -a` on 2026-11-24, on the native images of three
machines: 202 modules and 9,422 tests on each, none failed, everything
they use bound as it was asked for, and on 2026-12-16 252 modules and
11,632. That includes the module that starts
a hidden desktop and opens every application on it. A one node session on
the M4, started, given `echo up` and ended, timed from outside: 36 to 37
ms, five runs after the first, on the evening of 2026-11-24; 32 to 35 on
2026-11-10.

**The VP64 image is what an install needs.** `snapshot.zip` holds it and
no function files, so an install has nothing to bind from till it has
built something: its image has to hold every function the install uses
before then. That is a rule, `(boot-funcs)` in `lib/asm/boot_image.inc`, and
not a list of what one install was seen to read: everything in `sys/` and
`class/`, the kernel and Lisp, and 36 others by name, the font, pixmap and
path functions Lisp's boot asks for, the crypto a machine's key is made
with, the Net service's sockets, and the translators and the parser of VP
text. A new function in `sys/` or `class/` is in it without anyone saying
so. One elsewhere that an install binds too soon, and is not named, stops
the install with `Bind error:` and its name. `snapshot.zip` is 185,489
bytes on 2026-12-16, the VP64 image and the host program for Windows,
made again for the code alignment; it was 170,785 on 2026-11-24.

## A Network Learnt On The GPU

Digits, `apps/science/digits`, learns MNIST's handwritten digits with a network of
`lib/nn`, 784 inputs, 128 ReLU, 10 softmax, 101,770 params, a batch of 512.
Measured on an M4, sessions of 16 nodes, the kernel table on
2026-11-17, the epochs on 2026-11-18 from the app's own count of samples a
second on a hidden desktop.

The first layer forward, a sample at a time, against the same dense kernel
of the shader language, a scratch file not kept, run by its VP back end
and by the GPU over a whole batch:

| Run by | A sample |
|---|---|
| Lisp, the native dot a row at a time | 65us |
| The kernel as VP, batch 512 | 98us |
| The kernel on the GPU, batch 512 | 2.6us |

A GPU call has a wait of about 0.75ms however small it is, so a step is a
chain of kernels given to the GPU's one queue with a wait only at its end,
`lib/nn/gpu.inc` and `lib/nn/shaders`: the batch picked out of the data set,
which is put on the GPU once as its bytes, each layer forward, the loss and
its error, the error back, and each layer's weights moved down their
gradients. The params never leave the GPU but to be shown. An epoch of
55,000:

| How | An epoch |
|---|---|
| A farm of 16 children, the gradients summed in shared bufs | 0.75s |
| The GPU, a farm of one task, a step a job | 0.44s |

| Date | The farm | The GPU |
|---|---|---|
| 2026-11-17 | 1.42s | 323ms, a task of its own given its steps 8 ahead |
| 2026-11-18 | 0.75s | 0.44s, a farm of one, a step a job |

The farm's gain is the natives and the floats of 7.8. The GPU's loss is the
price of one protocol: its task is a farm of one, as the CPU's children are
a farm of many, and is given its next step when the last is answered, where
the task made by hand had 8 ahead. At a batch of 1,024 it is 0.36s an epoch,
151,000 samples a second, the farm 90,000. LeNet-5 at that batch learns
5,120 a second on the GPU and 18,000 on the farm: its convolutions are
natives on the CPU, and kernels of few long threads on the GPU.

The task made by hand first took 1,571ms an epoch: the keys of its bufs
were checked with `eql` on a list, which compares big numbers as objects, so
every step opened the bufs again and put the 55MB data set back on the GPU.

## The Links Between Nodes

How fast the nodes of a session talk over their shared memory links, the
baseline to hold them to after a change to the links or to the host,
`bench -m links`, `tests/bench/bench_links.lisp`. Measured on an M4, a
session of 16 nodes, 2026-12-08, the best of five runs:

| What | Time |
|---|---|
| A mail's round trip to another node | 145us |
| A megabyte there and back | 7.5ns a byte, some 133 MB/s |
| A system wide name heard by every other node | 63ms |

Each is what the link's own timings give. A link polls at least every 100us
when it is busy, `lk_sleep_min` of `sys/link/class.inc`, so a round trip of
two crossings and a mail at each end is some 150us. Mail goes over in
fragments of 6,104 bytes, five buffers to a channel, some 50us a fragment.
A name declared, `@Gui` say, is sent at the declaring node's next ping
tick, every 100ms, `ping_tick` of `sys/mail/class.inc`, and every node has
it at once, so a command run on another node in those first 80ms does not
see it: `launch` waits for the GUI's name since 2026-12-08 for that.

## The VP64 Target: A Blueprint for Silicon

`VP64` is not merely an emulation fallback; it is a fully specified, clean,
orthogonal 64-bit RISC instruction set with 16 general-purpose registers and 16
floating-point registers.

* **The Universal Installer:** The `vp64` `boot_image` serves as the golden
  master. Any platform capable of compiling a basic host C++ driver can
  immediately boot the VP64 image and bootstrap a native JIT environment.

* **Direct Hardware Viability:** The virtual processor architecture avoids
  complex microcode or CISC decoding stages. The translation from VP
  instructions to hardware ALU operations is near 1:1, making VP64 a direct
  blueprint for dedicated, hyper-efficient silicon hardware.
