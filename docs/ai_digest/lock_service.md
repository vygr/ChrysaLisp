# Lock Service (@Lock)

The `@Lock` service is a distributed, high-performance hierarchical lock
manager providing shared-read and exclusive-write synchronization across a
ChrysaLisp network cluster.

## Overview

Distributed coordination in ChrysaLisp avoids complex consensus algorithms and
heavyweight, pointer-chasing trie allocations. Instead, the lock service
leverages core vector and sequence primitives (`split`, `every`, `pmap`, and
O(1) list operations) to deliver robust synchronization in under 100 lines
of script code.

The service provides:

*	**Hierarchical Path Locking:** Parent paths lock out child paths, and child
	paths lock out parent paths automatically.

*	**Shared-Read and Exclusive-Write Semantics:** Multiple readers can access
	the same path or overlapping subpaths concurrently, while writers receive
	strict mutual exclusion.

*	**Path-Wise Strict FIFO Queueing:** Requests are evaluated in the order they
	arrive without queue jumping, preventing writer and reader starvation while
	allowing independent paths to proceed without head-of-line blocking.

*	**Fault-Tolerant Expiration:** Autonomous reclamation of abandoned locks
	when tasks crash, nodes disconnect, or client requests time out.

*	**Scoped RAII Macros:** `with-lock`, `with-read-lock`, and `with-write-lock`
	guarantee deterministic lock release across normal execution without manual
	release boilerplate.

*	**Audit History Ring Buffer:** In-memory, bounded ring buffer of recent lock
	acquisitions and releases for inspection, debugging, and testing.

## RPC Protocol and Data Structures

The client interface is defined in `service/lock/app.inc`. Communication with the
service uses standard message passing through a registered mailbox name.

```file
"service/lock/app.inc" "(enums +lock_type" "+lock_history"
```

The protocol supports four operation types:

*	`+lock_type_claim` (0): Request shared or exclusive access to a path.

*	`+lock_type_release` (1): Relinquish an existing lock on a path.

*	`+lock_type_history` (2): Query recent lock activity from the audit buffer.

*	`+lock_type_cancel` (3): Withdraw a claim a caller gave up waiting for.

And two locking modes:

*	`+lock_mode_write` (0): Exclusive lock mode. Conflicts with any active write
	or read on an overlapping path.

*	`+lock_mode_read` (1): Shared lock mode. Conflicts only with active writes
	on an overlapping path, permitting concurrent readers.

### Service Discovery and Resilient Startup

Client tasks locate the lock service dynamically via the system mail registry:

```file
"service/lock/app.inc" "(defun lock-service" ""
```

```file
"service/lock/app.inc" "(defun ensure-lock-service" ""
```

*	`lock-service` is `(mail-first "@Lock")`, the 24-byte `netid` of the
	registered `@Lock` mailbox across the local or remote cluster nodes, or
	`:nil` when there is none.

*	`ensure-lock-service` waits for `lock-service` with `(mail-await
	lock-service :nil :nil 2000000)`, up to two seconds, to absorb startup
	scheduling races when nodes or services initialize asynchronously: a
	service may not be heard of in the first moments of a session, and a slow
	machine with a lot to do takes its time to hear of one.

### Client API

Client applications interact with `@Lock` via RPC helper functions:

```file
"service/lock/app.inc" "(defun lock-claim-rpc" ""
```

```file
"service/lock/app.inc" "(defun lock-release-rpc" ""
```

```file
"service/lock/app.inc" "(defun lock-history-rpc" ""
```

*	`lock-claim-rpc` transparently ensures the lock service is running via
	`ensure-lock-service`, allocates a disposable mailbox, sends a claim
	request, and waits for confirmation. It defaults to `+lock_mode_write` if the
	mode argument is omitted, ensuring safe mutual exclusion by default. It waits
	10 seconds if not told how long, and then what was to be done under the
	lock is not done, `with-read-lock` and `with-write-lock` give `:nil`: say how
	long where the one before may be slow, and look at what is given back.

*	`lock-release-rpc` does not require a mode argument because a key can only
	ever reside in either the write list or the read list at any given moment.

*	`lock-history-rpc` requests recent lock and unlock events from `@Lock`,
	returning the audit log as a list of strings (or `:nil` if the service
	cannot be reached).

## Scoped Resource Acquisition (RAII Macros)

To eliminate leaked locks caused by missing release calls or unexpected flow of
control, `service/lock/app.inc` provides scoped locking macros:

```file
"service/lock/app.inc" "(defmacro with-lock" ""
```

```file
"service/lock/app.inc" "(defmacro with-read-lock" ""
```

```file
"service/lock/app.inc" "(defmacro with-write-lock" ""
```

### Syntax and Flexibility

The macros support both concise single-key forms and tuple configurations with
custom modes or timeouts:

```vdu
;; Simple single-key form (defaults to write mode and 10s timeout)
(with-lock "database/master"
	(update-records))

;; Tuple specification with custom mode and timeout
(with-lock ("database/users" +lock_mode_read 2000000)
	(query-users))

;; Explicit read lock (shared)
(with-read-lock "fonts/OpenSans.ctf"
	(load-font))

;; Explicit write lock (exclusive) with timeout
(with-write-lock ("output/build.bin" 5000000)
	(emit-binary))
```

### Macro Architecture

The macros leverage ChrysaLisp's hygienic macro facilities:

*	`list??` detects whether `spec` is a list tuple or a bare string key.

*	`gensym` generates unique temporary symbols (`k`, `r`) to prevent symbol
	capture or double evaluation of the key expression.

*	`static-qqp` generates compile-time quasi-quoted templates with prebinding,
	eliminating runtime quasiquote interpreter overhead without prematurely
	evaluating nested macro expansions during definition time. This guarantees
	that every macro expansion receives fresh `gensym` bindings, supporting
	safe, arbitrary nesting of locks (e.g. multi-file synchronization in `diff`
	and `patch`).

*	The acquired lock is held strictly for the duration of `body`, released
	immediately upon normal completion via `lock-release-rpc`, and the final
	evaluated expression in `body` is returned.

### Stream Lifetime Patterns and Lock Discipline

ChrysaLisp enforces a strict invariant: **file descriptors must be closed
before releasing synchronization locks**. Two idiom patterns are used across the
codebase depending on stream consumption:

1.	**Multi-Step / Iterative Processing (Explicit Binding):**
	When a file is processed across multiple loops or conditions, the stream is
	explicitly bound and cleared to `:nil` before exiting the lock block:

	```file
	"apps/desktop/docs/handlers/file.inc" "(with-read-lock file_path" "(setq stream :nil)))"
	```

	The ChrysaLisp [documentation viewer](../apps/docs.md) (`apps/desktop/docs/handlers/file.inc`)
	illustrates this pattern when rendering embedded `file` blocks. It acquires a
	shared read lock, streams matching lines into a memory buffer, closes the stream
	via `(setq stream :nil)`, and releases the lock before widget rendering.

2.	**Single-Operation Anonymous Streams (Automatic Cleanup):**
	When a stream is consumed directly by a single operation (e.g. `:stream_load`,
	`:stream_load_hex`, `lines!`, or `repl`), creating an intermediate stream
	binding is unneeded. The stream object can be passed anonymously:

	```vdu
	;; Buffer loading in Viewer, Edit, and Hexviewer
	(with-read-lock file
		(. buffer :stream_load (file-stream file)))

	;; Docs REPL execution
	(with-read-lock module
		(repl (file-stream module) module))

	;; Line-by-line scanning
	(with-read-lock file
		(lines! (lambda (line) ...) (file-stream file)))
	```

	The temporary stream is dereferenced and closed automatically upon function
	return before the enclosing `with-read-lock` exits and invokes
	`lock-release-rpc`. This guarantees the host file descriptor is closed before
	the lock is relinquished without boilerplate.

### Multi-File Synchronization (Nested Locking)

When commands like `diff` and `patch` operate on multiple files simultaneously,
`with-read-lock` forms are nested:

```vdu
(with-read-lock file_a
	(with-read-lock file_b
		(stream-diff (file-stream file_a) (file-stream file_b) (io-stream 'stdout))))
```

Because `with-lock` uses `static-qqp`, each nesting level receives distinct
`gensym` bindings, ensuring that inner lock releases do not clobber outer
lock state and both files are released deterministically in reverse acquisition
order.

### Paths Of A Store

A path in the [Storage service](storage_service.md) is locked as a file is,
with a key of `storage/` and the path in the store:

```vdu
(with-write-lock (cat "storage/" path)
	(defq data (storage-get path))
	(storage-put path (change data)))
```

*	The `storage/` prefix keeps store keys apart from the keys of host files,
	and the hierarchy holds as for any path: a lock of `storage/tree/apps`
	holds every object under it.

*	`@Lock` is one to a system and is not seen from another system. The lock
	orders the tasks of one system at a path. A member of the store on another
	machine is not held by it.

*	It is advisory. The store does not ask for it, and its client calls do not
	take it: the store's own rule, a path set to B provided it is A, is what
	stops a write being lost, and a writer still reads `:stale` from its put.

## Hierarchical Conflict Detection

Path relationships in `@Lock` are resolved using ChrysaLisp's native `split` and
`every` primitives.

```image
docs/diagrams/lock_paths.cwb
```

```file
"service/lock/app_impl.lisp" "(defun conflict?" ""
```

Paths are tokenized with `(split key "/")`. In ChrysaLisp, `split` acts as a
token scanner that automatically skips leading, trailing, and consecutive
delimiters without allocating empty strings.

The conflict test `(every (const eql) key_path (pfind %0 :path))` exploits the
property that `every` evaluates up to the minimum length of both sequences:

*	**Exact Matches:** `("a" "b")` vs `("a" "b")` compares 2 elements and
	returns `:t`.

*	**Ancestor vs. Descendant:** `("a")` vs `("a" "b")` compares 1 element and
	returns `:t` (the parent lock blocks child operations).

*	**Descendant vs. Ancestor:** `("a" "b")` vs `("a")` compares 1 element and
	returns `:t` (the child lock blocks parent operations).

*	**Disjoint Paths:** `("a" "b")` vs `("a" "c")` fails at index 1 and returns
	`:nil` (unrelated branches proceed concurrently).

*	**Root / Cluster Lock:** An empty key `""` or `"/"` produces `'()`. Because
	the minimum length of an empty list with any path is zero, `every` vacuously
	returns `:t`, cleanly locking the entire hierarchy.

## Queueing and Scheduling Architecture

The service maintains eight lists in `main`:

*	`lock_writes`: Currently granted exclusive write lock records.

*	`lock_reads`: Currently granted shared read lock records. Multiple readers
	on the exact same key are compacted into a single record where `:mode`
	stores the active reader count, keeping conflict scans O(unique paths).

*	`lock_pending`: Unfulfilled claim requests waiting in FIFO order.

*	`lock_history`: Bounded circular audit trail of recent lock operations.

*	`lock_known`: Every node the service has been routed to, so a node not yet
	routed to is not taken for dead.

*	`lock_gone`: Nodes missing from the routes, and since when, so their absence
	can be timed against `+lock_node_grace`.

*	`lock_granted`: The claims granted, as `(reply time)`, kept for a lease.

*	`lock_cancelled`: The cancels of claims that have not come yet, as `(reply
	time)`. Mail has no order over more than one route, so a cancel can come
	before its claim, and that claim is dropped as it comes: it would be
	granted to nobody.

### Path-Wise Strict FIFO Draining

The `merge-locks` function drains `lock_pending` from oldest to newest:

```file
"service/lock/app_impl.lisp" "(defun merge-locks" "new_pending)"
```

To eliminate starvation while preserving maximum concurrency:

1.	A candidate request checks for conflicts against active locks (`writes`, and
	`reads` if requesting a write).

2.	A candidate request also checks against a temporary `blocked` list containing
	all earlier pending requests in the current pass that could not yet be
	granted.

3.	If an earlier request on an overlapping path is blocked, all subsequent
	requests on that path are appended to `blocked` and deferred. This prevents
	a flood of incoming reads from starving an earlier pending write.

4.	Requests on independent, disjoint paths do not conflict with `blocked` and
	are granted immediately without head-of-line delays.

5.	A claim records the caller's node, taken from `(task-nodeid reply_id)`, and
	every node in `(lisp-nodes)` is added to `lock_known`, so a node not yet
	routed to is never taken for dead.

## Fault Tolerance and Expiration

In a distributed environment, holding locks indefinitely across task crashes or
network partitions causes cluster-wide deadlocks. The lock service solves this
with a three-tier expiration strategy driven by a periodic 1-second timer tick:

```file
"service/lock/app_impl.lisp" "(defun purge-expired" "changed)"
```

### 1. Ephemeral Node Failure Detection

Every `reply_id` is a 24-byte `netid` tuple containing an 8-byte mailbox ID and a
16-byte `node_id`.

When a node reboots, the kernel generates a brand-new, random `node_id`. The old
`node_id` is purged from `(lisp-nodes)` across the cluster.

`purge-expired` takes a write record's node from `(pfind rec :node)`. A node
counts as dead only if it was in `lock_known`, is gone from the routes, and has
stayed gone longer than `+lock_node_grace` (5 seconds), its absence timed in
`lock_gone`; the routes shift about while a network settles, and a node missed
for a moment would have its claims dropped. Writes are revoked at once, and a
read only when its lease expires.

### 2. Caller Timeout Pruning (Ghost Lock Prevention)

In `lock-claim-rpc`, the client creates a transient mailbox `mbox` and awaits
confirmation using `mail-read-timeout`. When that timeout expires, the RPC
exits and `mbox` is immediately deallocated by reference counting.

On that timeout `lock-claim-rpc` sends `+lock_type_cancel`, and the service
withdraws the claim there, whether it is still waiting or already granted.
`merge-locks` drops a pending request from `lock_pending` after twice its
timeout, rather than granting a lock that will never be released: that is
for a caller that could not cancel, and waits twice as long so the cancel
comes first.

### 3. Active Lease Expiration (TTL)

If a task crashes, leaks, or hangs on a surviving node without releasing its
lock, `purge-expired` checks whether `(- now (pfind rec :time))` has exceeded
`+lock_default_lease` (60 seconds by default). Expired locks are revoked using
O(1) swap-and-pop removal, and `merge-locks` immediately grants waiting
waiters.

## Audit History and Diagnostics

The service records an audit log of lock grants and releases in a bounded
circular buffer:

```file
"service/lock/app_impl.lisp" "(defun log-lock-history" "+lock_max_history))))"
```

*	Each transition appends a formatted event string: `"<key> (<action> <mode>)"`,
	for example `"docs/ai_digest/lock_service.md (lock write)"` or
	`"fonts/OpenSans.ctf (unlock read)"`.

*	Once the buffer reaches twice `+lock_max_history` (512 entries) it is cut
	back in place to the last 256, the trim done only then, so it does not run
	on every lock.

*	**TUI `locks` Command:** The CLI tool `cmd/locks.lisp` queries
	`(lock-history-rpc)` and prints recent lock transitions directly in the
	terminal.

*	**Automated Verification:** System unit tests (`tests/service/lock.lisp`)
	inspect `(lock-history-rpc)` to verify that single-file commands (`save`,
	`cat`, `ctf`), multi-file nested locking commands (`diff`, `patch`), and
	cleanup operations (`rm`) acquire and release the correct lock modes and
	paths.

## Service Implementation

The complete main loop for `service/lock/app_impl.lisp`:

```file
"service/lock/app_impl.lisp" "(defun main ()" ""
```