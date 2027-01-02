---
name: chrysalisp
display-name: ChrysaLisp
description: Use when writing, reviewing, or modifying ChrysaLisp code (Lisp .lisp/.inc, VP assembler .vp). Covers idioms, primitives, and architecture.
---

# ChrysaLisp Coding Skill

Read [bedrock.md](bedrock.md) first, before any work: the facts of the
language that are most often got wrong, each tried in the REPL.

ChrysaLisp is a unique, LISP-like, distributed, message-passing, parallel
processing MIMD OS and language. It features a portable Virtual Processor (VP)
architecture, its own build tools, native translators, a hyper-fast Lisp
interpreter, and extensive class libraries at both the VP assembler and Lisp
levels.

The system is a direct evolution of its bare-metal predecessor, Taos OS.
Its features and syntax emerged from first-principles engineering focused on
creating a high-performance, distributed system; convergence with Lisp was a
discovery, not a design goal. It fundamentally rejects traditional Lisp
implementation details (such as cons cells and tracing garbage collection) in
favor of vector primitives that map directly to high-performance hardware.
ChrysaLisp treats the host OS as a set of drivers via its Platform
Implementation Interface (PII), rather than acting as a runtime dependent on
one.

## Contents

Find the task below and read that section, or that file, in full before acting,
rather than skimming. Sections marked mandatory apply to every task.

Reference files, in this folder, `.claude/skills/chrysalisp/` of the tree,
read on demand:

*	**[lisp-disciplines.md](lisp-disciplines.md)**,
	`.claude/skills/chrysalisp/lisp-disciplines.md`. Mandatory before
	writing or reviewing any Lisp code. The Lisp rules in full, each with
	its reason and examples.

*	**[vp-assembler.md](vp-assembler.md)**,
	`.claude/skills/chrysalisp/vp-assembler.md`. Read before touching a `.vp` file. Registers, method boilerplate,
	`gen-create` / `gen-type` headers, `assign` and frames, field
	helpers, raw VP loops, calling conventions, and the lowering workflow.

Sections of this file:

*	**[Output Directives (Mandatory)](#output-directives-mandatory)**
	Mandatory. How to present work: diffs not whole files, tab indentation,
	`.md` wrapped at 80 columns with blank lines between elements.

*	**[Documentation Index & AI Digest](#documentation-index--ai-digest)**
	Where the deep-dive documents are, through `LLM.md`. Go there for design
	rationale this skill only summarises.

*	**[Core Architectural Philosophies](#core-architectural-philosophies)**
	The three philosophies and the ephemeral `netid`. Read before designing
	anything new, they explain why the usual machinery is absent.

*	**[The Lisp Implementation & Symbol Engine](#the-lisp-implementation--symbol-engine)**
	How the interpreter is built: vector primitives, symbols, environments and
	lookup. Read when performance or evaluation order matters.

*	**[Core Lisp Disciplines (Must Follow)](#core-lisp-disciplines-must-follow)**
	Mandatory for any Lisp code. A one line summary of each rule.
	The full text is in `lisp-disciplines.md`.

*	**[Virtual Processor (VP) Assembler Guide](#virtual-processor-vp-assembler-guide)**
	What the VP guide covers. The guide itself is in `vp-assembler.md`.

*	**[Numerical Representations & Systems](#numerical-representations--systems)**
	The three number types, `num`, `fixed` and `double`, and their vector forms.

*	**[Subsystems & Architecture Reference](#subsystems--architecture-reference)**
	The shared memory link protocol, service names and their scope, the
	distributed JIT build pipeline, and the two-pass GUI layout.

*	**[File & Naming Conventions](#file--naming-conventions)**
	What each file extension is for and how functions, variables, constants and
	globals are named.

*	**[Direct REPL Access (`lisp -r`)](#direct-repl-access-lisp--r)**
	How to try a snippet from the host shell before it goes into a file.

*	**[Building & Binary Verification](#building--binary-verification)**
	The `make` command and its options, the lint tools, and the checks to run
	before a commit.

## Output Directives (Mandatory)

*	Do not emit entire unmodified source files. Provide focused diffs or
	concise cut-and-paste snippets indicating exact locations.

*	Always use 4-space tab indentation in ChrysaLisp source code and
	documentation.

*	Always place a blank line between all documentation elements in `.md`
	files, including between individual bullet points and sub-bullets.

*	Always wrap ChrysaLisp `.md` documentation at 80 columns (do not wrap
	source code blocks).

*	A ```` ```lisp ```` block of a document is run, by the Docs app as its
	page is drawn and by `tests/system/apps.lisp`, each in an
	environment of its own: it imports what it uses and runs as it stands.
	Code only to be read, an API's `(name args) -> result`, goes in
	```` ```vdu ````.

## Documentation Index & AI Digest

For comprehensive architectural guides, design rationale, and system
deep-dives, consult `LLM.md` in the workspace root. How the core of the
language fits together, its families and the tools that bridge them, is
`docs/ai_digest/core_families.md`: read it before writing much Lisp. `LLM.md` is the master
index and reading guide for all the technical documents in `docs/ai_digest/`,
organized by category:

*	**Core Architecture:** Genesis, philosophies, memory model, and object
	hierarchies (`0–8`).

*	**Virtual Processor (VP):** Translation, classes, functions, SIMD, and
	emulator (`9–13`).

*	**Lisp Language & Primitives:** Modern Lisp, Four Horsemen sequence
	transformations, flow-through, and built-ins (`14–20`).

*	**Advanced Lisp:** Dual vtables, closure-less design, O(1) calling,
	modules, REPL/JIT and exceptions (`21–26`).

*	**Data Types & Streams:** Numerics, text parsing, regexps, streams, pipes,
	and slicing (`27–34`).

*	**GUI Framework:** Views, widgets, compositor, vector graphics, and text
	stack (`35–42`).

*	**Distributed OS & Networking:** Fault tolerance, dynamic code, IPC, task
	farming, and streaming pipelines (`43–48`, `66–67`).

*	**The two primitives documents are for skimming** (Chris,
	2026-12-08): `docs/ai_digest/lisp_primitives.md`, what `root.inc`
	gives, and `docs/ai_digest/library_primitives.md`, what each library
	does, by subject. Handwritten summaries a user reads top to bottom for
	a feel of what there is: a section a subject, a line of what it does,
	its calls grouped, a signature each of the main ones from the source's
	own comment, and its own page named last. No tutorial, no examples, no
	reasons: the detail is the page's, every function's is
	`docs/reference/functions.md`, which `make docs` makes. A new library,
	or a new call of `root.inc`, goes in the one or the other as it lands.

## Core Architectural Philosophies

### Philosophy 1: "Well, Don't Do That Then!"

ChrysaLisp pragmatically avoids common systems programming problems rather
than engineering complex machinery to manage them:

*	**Concurrency Without Race Conditions:** Sidesteps shared-memory race
	conditions by running completely isolated tasks communicating via
	message passing rather than shared-memory threads.

*	**Performance Without GC Pauses:** Eliminates garbage collection pauses
	entirely by using reference counting and a memory model built strictly
	on vector primitives instead of traditional `cons` cells.

*	**Security Without Complex Memory Protection:** Avoids self-modifying
	native code and complex W^X policies. The native code engine is
	immutable and ROMable. Dynamic optimizations and runtime changes occur
	by patching Lisp data structures (the "script") in RAM, which the engine
	executes.

*	**Radical Simplicity and Speed:** The entire boot image for a RISC CPU
	is around 200 KB (fitting inside L1 cache), and a full OS rebuild
	completes in under 0.1 seconds on a modern laptop.

*	**No Paranoid Guarding Against Things That Cannot Happen:** Validate
	data strictly at the boundary (e.g. `+config_version` when loading
	persisted state, or protocol validation when receiving network
	packets). Once verified at the boundary, trust internal invariants.
	Never sprinkle defensive type checks like `(if (not (str? x)) ...)` on
	internally produced or schema-guaranteed values; redundant checks
	waste performance and clutter code.

### Philosophy 2: "Be Formless, Shapeless, Like Water"

The system is engineered for fluid adaptability and distributed scalability:

*	**Formless Network:** The network is an emergent entity defined solely
	by active nodes and links. Communication is completely location-
	transparent: `(mail-send)` behaves identically whether the target task
	is on the same core, a separate core, or a remote machine.

*	**Dual-Mode Task Placement:**

	*	**Application-Directed Placement:** Programs query `(lisp-nodes)`
		and use libraries like `lib/task/farm.inc` to explicitly distribute
		workloads (e.g. random or round-robin placement).

	*	**Kernel-Assisted Emergent Placement:** When spawning a task with
		`+kn_call_run`, the kernel initiates a decentralized load-
		balancing search. It compares its local `task_count` against
		immediate network neighbors. If a neighbor is less loaded, the
		entire spawn request flows "downhill" to that node without
		spawning locally. This cascades across hops until settling in a
		local minimum ("valley"), where the task finally spawns.

### Philosophy 3: "Know Thyself" — Cooperative Internals

Internal primitives are designed with intimate awareness of the cooperative
execution model:

*	**Cooperative Tasks and Small Stacks:** Tasks are cooperatively
	scheduled and non-preemptible, yielding only at explicit points (e.g.
	`task-sleep`, `mail-read`, `task-slice`). This guarantee allows tasks to
	operate safely with small, fixed stacks (6 KB, `tk_stack_size`),
	minimizing footprint and enabling high concurrency.

*	**The Iterative Idiom:** Deep recursion on machine stacks is strictly
	prohibited by the small stack size. ChrysaLisp pervasively uses
	**iteration with an explicit heap-allocated `list` as a work stack**
	(used in `lisp :read`, `host_gui :composite`, etc.).

*	**Synergy with O(1) Cache Performance:** Flatter iterative lexical
	scopes keep symbol bindings stable, preventing the churn of deep
	scope chains and maximizing cache hits in the symbol engine.

*	**Dual HMap Tree Duality:** Every object instance is fundamentally an
	`hmap` participating simultaneously in two hierarchies:

	*	The dynamic **Containment Hierarchy** traversed at runtime via the
		`:parent` key for inherited appearance attributes (such as
		`:paper` or `:font`).

	*	The static **Class Hierarchy** resolved via the `:vtable` key
		pointing to a compile-time-composed, flattened `hmap` of method
		pointers. Method dispatch (`(. obj :method)`) is an immediate
		two-step O(1) lookup without any runtime inheritance traversal.

*	**Lock-Free, State-Aware Algorithms:** Non-preemption permits safe,
	lock-free data updates:

	*	*Atomic Swap Pattern:* Shared caches (such as `font :flush`)
		prepare changes on a private copy and commit via an atomic pointer
		swap across non-yielding sequences.

	*	*Robust Iterator Pattern:* Iterators like `hmap :each` support
		in-place deletion of the current item via swap-and-pop `erase`,
		intelligently resynchronizing state after callback execution.

### The Unambiguous, Ephemeral `netid`

Network identity is based on the tuple `(mailbox_id, node_id)`:

*	**`node_id` (Ephemeral Node Identity):** Generated randomly each time a
	node boots. If a node restarts, its `node_id` changes, preventing
	messages meant for a previous incarnation from ever delivering to the
	new one.

*	**`mailbox_id` (Disposable Mailbox Identity):** A 32 bit counter, a
	new id each `(mail-mbox)`, which gives it as a `netid` object. The
	counter steps past any id still in use and wraps, so an id is used
	again only after 2^32 mailboxes. The mailbox is freed when that object
	is let go of, its last reference gone: `:netid :deinit` calls
	`:sys_mail :free_mbox`, and there is no Lisp call to free one by hand.
	The ID is then invalid; `:sys_mail :validate` finds no mailbox of it,
	and `:sys_mail :send` frees mail sent to it as junk.

*	**Practical Pattern:** For any distinct conversation, transaction, or
	request-response cycle, allocate a fresh mailbox. Freeing the mailbox
	instantly drops late-arriving responses, eliminating stale messages,
	sequence-number tracking, and zombie tasks.

## The Lisp Implementation & Symbol Engine

ChrysaLisp's interpreter is self-hosted (`class/lisp/`, root environment in
`class/lisp/root.inc`) and built for maximum throughput:

*	**Vector-Based Primitives:** Sequences are flat vectors rather than
	linked lists; all traversal and manipulation map to indexed vector
	primitives (`elem-get`, `slice`, `splice`).

*	**No-Layer FFI:** Direct zero-overhead calling between Lisp forms and
	underlying Virtual Processor (VP) machine instructions.

*	**O(1) Symbol Lookup & Single-Bucket HMaps:**

	*	Environments are trees of single-bucket `hmap` objects. Single-bucket
		tables avoid hash division/modulo math and minimize allocation
		costs.

	*	A number of buckets more than 1, `(env n)`, `(env-resize n)`, an
		`:hset` or `:hmap` made in VP, is made up to the next power of
		two, and a key's bucket is the low bits of its hash, no divide:
		`(hset-buckets)`, `class/hset/class.inc`. So a hash used for such
		a map must be good in its low bits: a string's, a number's and a
		vector of numbers' are, an object's address is not, its low three bits are 0.

	*	Interned symbol objects carry a cached field: `str_hashslot`.

	*	When a symbol is bound (via `defq` or argument binding), the
		runtime stores the binding and immediately writes the slot index
		into the symbol's `str_hashslot`. Lookups do not perform initial
		linear scans; they execute as direct indexed reads.

	*	On a miss of the cached slot, `:hmap :pfind` scans the bucket
		once and writes the slot found back into `str_hashslot`; `:hmap
		:cfind` scans the bucket on each lookup.

*	**Linkerless VP Code Generation:** VP compilation emits symbolic
	dependency paths in a links section. The `boot-image` tool resolves
	these to relative offsets, and `sys/load/init` performs runtime
	rebinding to absolute addresses in fractions of a second.

## Core Lisp Disciplines (Must Follow)

Mandatory for any Lisp code. Before you write or review Lisp, read
[lisp-disciplines.md](lisp-disciplines.md) in full. It gives the reason for
each rule and worked examples of the right and wrong way. In short:

*	**Tab Style:**
	Indent with tab characters, 4 wide, in source and in documentation.

*	**Indentation and the `fmt` Command:**
	A line is one tab in from the line its enclosing form opened on. Forms
	that open on the same line are each a tab further in, so the indent
	shows which form owns a line. `fmt` applies this and lays out each form,
	changing only white space.

*	**Sensible `defq` and `setq` Line Wrapping:**
	Pack several variable and value pairs per line, up to about 80 to 100
	columns, and combine consecutive `defq` forms into one.

*	**Type-Dependent Equality with `eql`:**
	`eql` is not `=`: `=` is of numbers only, by value, IEEE for doubles,
	`eql` of two objects of any kind, a number by its bits, a string by
	its text. Every vector, `:array` and all built on it, `:list`,
	`:nums`, `:fixeds`, `:doubles` and the rest, is compared by `:array`'s
	one test: the same object, or one of the same class and length with
	the same bits in every slot. A `:nums` holds its numbers in its slots;
	a `:list` holds object addresses, so each must be the very same
	instance. A
	number written in the source is one object wherever it is read, so
	`(eql (list 1 2) (list 1 2))` is `:t`, but a number worked out, `(+ 1
	1)`, a string or a list inside is another instance: it is all the
	address in each element's slot. A map or a set is itself and no other.
	`hash` of a list is of its own address, of a numeric vector or a
	string of its contents. What equality a list of references needs is the
	application's to decide and write, by design.
	The usual answer is to compare what they print, `(eql (str a) (str
	b))`, as the test suite's `equal?` and `assert-list-eq` do: a string
	prints quoted and a symbol bare, but a `:list` and a `:nums` of the same
	numbers both print `(1 2)`.

*	**Only `:nil` Is False:**
	`0`, `""`, `'()` and `(list)` are all true. Test emptiness with
	`empty?` and `nempty?`, never by the value itself.

*	**Multi-Argument (N-ary) Comparisons & Range Checks:**
	Comparisons take any number of arguments, so write a range test as one
	chain, `(<= lo x hi)`, never `(and (>= ...) (<= ...))`, and name the limits
	as constants.

*	**Dynamic Scoping (No Lexical Closures):**
	A function runs in its caller's environment and captures nothing, so pass
	context in or have it exist in the caller.

*	**Manual Scope Control (`env-push` / `env-pop`):**
	`(env-push [env])` and `(env-pop)`, which takes no arguments and returns
	the popped environment. Pair every push with a pop, and note `defq` defines
	into the pushed environment. A module file is `;module (env-push)` at its
	head and `;module (export-symbols '(...))` then `(env-pop)` at its foot.
	A module left without its `(env-pop)` works, so nothing says so, `check`
	neither: but the app that imports it runs on inside the module's
	environment, which then outlives the app, and its node holds more each
	time the app is opened and closed. `tests/release/app_leaks` finds it, the
	only test that does.

*	**Destructuring & Tuple Unpacking (`bind`):**
	Unpack sequences with `bind`, not ladders of `elem-get`. `&` skips one
	element, `&ignore` discards the rest, and leaving it off a longer sequence
	is an error.

*	**DO NOT Shadow Built-in Function Names:**
	Never name a variable `str`, `list`, `path`, `first` and so on,
	variables and functions share one symbol space. Some look like plain
	words: `path`, `reach`, `swap`, `most`. A call of one is bound to the
	built-in as it is read, so `(defq reach (lambda ...))` then `(reach i)`
	calls the built-in, "not_a_function" with `i`. Ask a fresh node,
	`(get 'name)`, before using a name. Find where a strange error comes
	from with `lib/debug/frames.inc`, `tests -f -m`, and prints together.

*	**A Macro's Name First In A Parameter List Is A Call Of It:** `(defun go (bits
	way) ...)` expands `(bits way)`, and fails as the file is read, `(bind (param ...)
	seq) wrong_num_of_args`, Obj the macro's own parameters (2027-01-01).

*	**Sensible Line Wrapping for `defq`, `setq`, and `bind`:**
	Stay within about 80 to 100 columns, neither one pair per line nor one
	sprawling line.

*	**Static `'()` vs Independent `(list)`:**
	`'()` is one shared static list. Use `(list)` for any list you will mutate.

*	**Control Flow and Error Prevention:**
	There is no `return`, the last expression is the result. `catch` and
	`throw` work in every build, but they are for faults, not for steering
	normal code: validate inputs instead. `(catch form handler)`: a handler
	that gives `:nil` throws the error on, any other value is the catch's.

*	**Conditionals & Branching (`if`, `ifn`, `when`, `unless`):**
	The else of `if` and `ifn` is an implicit `progn`, never wrap it. Use `ifn`
	and `unless` rather than `(if (not ...))`, `(nor ...)` and `(nand
	...)` rather than `(not (or ...))` and `(not (and ...))`, embed the
	`defq` in the test, use `min` and `max`, and keep a short conditional
	on one line.

*	**Lists as LIFO Stacks & The Rocinante Collector Pattern:**
	`push` returns the list and takes several elements, so build a list with
	`reduce` and `push`, not `each` and `push` into a temporary.

*	**Pragmatic Lambda Usage (`#` vs `lambda`):**
	`#` for compact callbacks, `lambda` to destructure or name arguments, and
	never `bind` inside a `#`.

*	**Variable Binding and Shadowing:**
	`defq` rather than nested `let`. `bind` defines new local bindings and does
	not update outer variables, use `setq` for that. `gather` pulls several
	values from a map.

*	**Object Syntax & Sensible Wrapping:**
	`(. obj :method)`, `.->` chains, `get`, `def` and `set` for properties,
	with property pairs flowed two or three to a line.

*	**Anaphoric Loop Index `(!)`:**
	`(!)` is the current index inside `each`, `each!`, `map`, `map!`,
	`every`, `some`, `some!` and `lines!`, counted from the start of the
	sequence, not of a span.

*	**Short Anaphoric Lambdas `(# ...)` vs `(lambda ...)`:**
	Use `(# ...)` with `%0`, `%1`, and never write `(lambda (%0) ...)`.

*	**Compile-Time Constants:**
	Wrap arithmetic or lookups on constants in `(const ...)`. A number is
	written as the kind it is, `60d` `0.05d` `1e9` a double, `60f` a float,
	with no `(const)` and no `(n2d 60)`: each is the one instance (2027-01-01).
	A `+name` is for what one means, where it is used often. `const` puts the
	value itself into the code, so a list made there is then run as a form:
	`(const '(:a 1 :b ("x")))` calls `("x")`, `not_a_function`. A constant
	list is written quoted, `'(:a 1 :b ("x"))`, no `const` (2026-12-07).
	A function named in `(const fn)`, or called, is defined above its use,
	or `const` finds nothing as the file is read, `symbol_not_bound`; run
	`forward files...` (`cmd/forward.lisp`) on what is changed, and move
	the definition up, never take the `const` away to quiet it.

*	**Top-Level `defun` Definitions (Prebinder Rule):**
	Never nest a `defun` inside another form, the prebinder only sees top-level
	forms.

*	**GUI Application Event Loop Pattern:**
	The standard shape of a GUI app `main`, a mailbox select loop.

*	**NEVER Run GUI Code from TUI or Test Environment:**
	GUI classes do not exist under `./run_tui.sh`. Pipe a snippet to `./run.sh
	-n 1 -f` instead, see the `chrysalisp-gui-apps` skill.

*	**Short-Circuiting, Embedded Binding, and Branching (`and` / `or`):**
	Bind inside the predicate that uses the value, order tests for the fastest
	failure, and put the `(and ...)` straight in the `cond` test.

*	**Spans and Parts of Sequences:**
	Walk part of a sequence, or two side by side, with `each!` and friends
	and a start and end, no copies. There is no `range`: a span is an
	iterator over `'()`, `(!)` the number; a count is `times` or `for`.

*	**No Recursion:** a `(list)` is the stack, as `flatten` does.

*	**Characters Are Literals:** `"\n"` `"\q"` `"\xNN"`, never
	`(ascii-char ...)`.

*	**Time with `time-it`:** `time-it`, `time-add` and `time-report` of
	`root.inc`, never `pii-time` loops by hand.

*	**Traps:** read `docs/ai_digest/lisp_traps.md`, and the list in
	lisp-disciplines.md.

*	**Use What Is There:** grep `cmd/` and these skills before a new part;
	one library facility, not two; the tree's own commands, not host
	scripts; `check` before a first run, `brackets` for a strange error,
	and a `check` rule for each fault the source shows.

*	**Ownership Is a Tree:** back links are weak refs, letting go of the
	last ref frees all.

*	**Mail Is Unordered:** streams give order; a new mailbox drops late
	mail.

*	**A Str Sent Is the Receiver's:** on the one node mail is not copied,
	so never write into one sent; one kept to send again goes as `(cat msg)`.

*	**Messages Drive, Inactivity Dissolves:** messages drive an app's
	states, acks, stops and exits are courtesies that make a change quick,
	and inactivity ends the rest: every task has a time it goes by, a
	child its idle time, a parent its patience. Read it before any design
	of two tasks. A child that asks its app for something in the middle
	of a job waits on its own mailbox as well, `(mail-select (list reply
	main))`: the app may close first, never answer, and tell it to go.

*	**A Matrix Is Made from Its Raw Variables,** never updated in place.

*	**`sort` Takes a Comparison, not a Test:** `(sort list fcmp)` goes by
	the sign of what `fcmp` gives, as `cmp` does for strings: negative,
	zero or positive. A test that gives `:t` or `:nil`, `(< (first a)
	(first b))`, leaves the list in no order, with no error. Write `(if (<
	(first a) (first b)) -1 1)`, or `(- a b)` for numbers of one kind.
	Water's sonar heard any six stones, not the nearest, and Space's
	crunches not the loudest, so, till 2026-12-01.

*	**Bits Are Named by `bits`, Tested by `bits?`:** `(bits +type 0 (bit
	stone weed silver ...))`, `lib/class/struct.inc`, gives each name its
	own bit, a constant, and throws "Bit redefined !" on a name given
	another, a second `(bits +type ...)` of other names in one environment
	among them, so no two things share one. Never write the numbers,
	shift for them, or keep a list of them: a bit is its name,
	`+type_weed`. `(bits? val mask ...)` builds the `(/= 0 (logand ...))`,
	folding constant masks into one; `(bit-mask a b)` joins them for a
	value passed on. Water gave its weed 2 by hand where `(<< 2 kind)` had
	put its first fish, which then took fronds for mates and stopped the
	app, 2026-12-01.

*	**`case` Is Not `cond`:** its default clause is `(:t body)`. A last
	clause of one form, `(+type_ray)`, as `cond`'s default, is a clause
	whose key is that form, evaluated if a `+` name, and no body: what
	matches no key gives `:nil`, with no error. Water's rays had no type
	so, found when the physics refused it, 2026-12-01. Write `(:t ...)`,
	or the key, `(3 +type_ray)`.

*	**A Body of `lib/physics` Has a Type and a Mask:** its type what it
	is, always said, never 0, and its mask the types it meets, -1 all if
	not said, never 0, as a look's mask is the types it finds. Two bodies
	meet if each is of a type the other's mask has; a sense meets what its
	mask has and is met by nothing. One a type or mask of none or 0 is
	refused, named, at once: a forgotten one is a fault seen, never a
	thing that silently meets nothing. A thing nothing bumps still has a
	type, in no mask, and is seen by a look. `docs/lisp/physics.md`.

*	**Fields Of A Message, In A Hot Loop:** `getf->` is a `map!` of a
	lambda over its fields, a call of Lisp a field. Where it runs for each
	of thousands of draws, slice the head the once and read each field by
	`getf` of its own, one native call each: the GPU child's draw went
	from 5.2 µs to 2.3 with that and a memo of the draw before, 2026-12-03.
	`obj-get`, `get-uint` and `get-long` are bounded by the heap cell the
	object is in, so they refuse an index far into a big message: read a
	field of one from a slice of it. And a symbol written in a
	`static-qq` template, not spliced with `,`, is bound where the macro
	is made: a macro's object is an argument, `,obj`, as `getf` has it.

## Virtual Processor (VP) Assembler Guide

Before you write or change a `.vp` file, read
[vp-assembler.md](vp-assembler.md) in full. It covers:

*	Register Architecture

*	VP Method Definition Boilerplate

*	Generated Function Headers (`gen-create`, `gen-type`)

*	The `assign` Macro & Frames

*	Field Helpers & Sorted Memory Transfers (`load-fields`, `save-fields`,
	`assign-fields`)

*	Hot Loops

*	Symbols, Registers and Slots

*	Calling Conventions & Register Introspection

*	Systematic VP Lowering Workflow

## Numerical Representations & Systems

`docs/lisp/numerics.md` is the doc. The number classes are a ladder of
what each kind can do, a vector class beside each:

	:num -> :fixed -> :double -> :float
	:nums -> :fixeds -> :doubles -> :floats

Beside them, raw storage with no maths, `(bytes ...)`, `(shorts ...)` and
`(ints ...)`: an element its bits, read never sign extended, written its low
bits; `(nums-convert src dst [signed])` to and from numbers.

*	**One transform of many records, in columns, not a loop of them.**
	`(mat4x4-vec3-mul m v)` and `(mat4x4-vec4-mul m v)`, `class/lisp/root.inc`,
	take a packed run of vec3s or vec4s, as `(quat-vec3-rot q v)` does;
	vec3-mul turns, it does not move: add the move as a run of it.
	`(splice src (floats) idxs)` gathers fields of strided records into
	a run, each range a field then `0 0` of the empty second, and
	puts them back from `(cat new_fields src)`, the ranges made once for
	each count. A quaternion on the left is a 4x4 matrix. Armour's
	`(wreck-place)`, 1,700 instances turned and moved, 1071 us a leaf
	at a time, 192 us so, bit-identical.

*	**`num`:** 64 bit signed integers.

*	**`fixed`, `fixeds`:** 48.16 fixed point, what drawing works in, the
	Canvas, fonts and paths: `frac` `floor` `ceil` `recip` `sin` `cos`.
	`+fp_shift` is 16.

*	**`double`, `doubles`:** 64 bit IEEE doubles, Lisp's general real
	number, adding `exp` `log` `tanh`, the inverse turns `atan` `asin` `acos`
	`atan2` (`root.inc` since 8.0),
	and `quant`. Of a fixed these are an error, so a fixed made a
	double for one, as Sunclock does. `sys/math` has each as `:d_` and `:f_`,
	and holds to the shader compiler's contract: only `:r0`-`:r2` and
	`:d0`-`:d3` trashed, a value kept across a step in a stack slot. A
	routine says what it trashes and keeps to it, its callers keep a value
	in the rest: `q_sin` holds its constants in `:r2` over `f_sin`.
	`d_sin` and `d_cos` are fdlibm's, brought to an eighth of a turn,
	within an ulp or two, `cos 0` exactly 1.

*	**Shapes of fields:** a mesh made of a field is an `Iso-field` of
	`lib/mesh/surface.inc`, its shape a method `(:field x y z)` in the cube
	-1 to 1, made by `(Mesh-iso iso 0d)`; its parts run together by
	`(iso-smooth-min)`, a shape at random of `(iso-picks seed n)` so it is
	the same on every node, ways out by `(iso-way)`; a rock is `Iso-rock`
	of `lib/mesh/rock.inc`. An app keeps its own shapes, never its own
	copy of these. `tests/lib/mesh/surface`. Levels of detail of one thing morph,
	`lib/mesh/morph.inc`: `(mesh-morph fine coarse)` gives each corner its
	nearest place and normal on the coarser, 13 floats a corner, for the
	vertex shader to mix toward as it goes further off; the coarsest
	`:nil`, its own. Levels of a thing that is centred, a baked rock, are
	all moved by the one middle. `tests/lib/mesh/morph`.

*	**Closed curves and their heights:** `lib/math/curve.inc`, control
	points round a loop, knot or ring, the centripetal spline through
	them, sampled a step apart, how they turn, tight bends eased, where
	they cross themselves and whether they keep clear; `lib/math/profile.inc`,
	heights round one within a grade, each crossing bumped apart by its
	clear. Drive's circuits are made of them. `lib/math/` is the maths and
	the geometry of paths and curves; what makes, loads or shapes a mesh is
	`lib/mesh/`. `tests/lib/math/curve`.

*	**Solids along a line:** `lib/mesh/` path, solid, sweep and check: a
	section swept along a path's frames, `(sweep-along)`, each face turned
	by its outward normal, every solid closed and wound right, which
	`(mesh-edges)` and `(mesh-misturned)` check; an app's furniture is
	sections and their sweeps, never faces put by hand. Each solid is made
	by the one chunk that owns its samples. `tests/lib/mesh/sweep`.

*	**Land is filler, it decides nothing:** the track and its furniture
	decide every edge first; the land only fills between them.
	`lib/mesh/land.inc`: the places under each road and its berm are
	seeds of its level, a structure's too, and `(land-spread)` grows them
	into a cutting's ceiling and a bank's floor, nowhere steeper than
	their slopes, so no line where one rule hands over to another can step
	it. Where two roads have no room for a slope between them, that is a
	structure's to take, a junction's, never a land rule's: the land
	patched place by place only moves the step (2026-12-04). It stays a
	height field cut by feature lines; anything with a hole through it, a
	tunnel, is a structure owning that topology, the land opening where it
	meets it. Each chunk's grid is made the slopes' reach bigger and cut
	back, so chunks agree.

*	**A mesh is of one source, and has no hairs:** every height a mesh
	tool puts in a mesh comes from the one grid of it, never from a second
	sum of the same thing: the cut along a portal's face took its heights
	from a grid of its own, `land-at`, and the two came apart, a spike in a
	mouth one day and land in the bores the next, any change to the land's
	shape a new fault there (2026-12-04). And no two vertices a hair apart:
	a point within `+land_weld` of another, a step, a turn over, a hung
	foot, is that point, decided in the one function every caller goes
	through, so no tool makes a sliver or two vertices of a micro
	difference (Chris, 2026-12-04). Measure both on every change to a mesh
	tool: vertices within 1 cm and not the same, in their cell and those
	round it, and triangles under 0.3 cm2, none at all too.

*	**Measure before naming a cause:** a cause said from a picture and
	not measured has been wrong more than once in a row (2026-12-04): trace
	it to the line of code that makes it, which writer set the value, and
	a change that does not fix what it was for comes out at once, whatever
	else it seemed to do, or changes pile up that nobody knows the effect of.
	Drive saves what the last frame saw to `drive.tre`, `:eye` `:look` `:up`
	`:right` `:spread` `:size` `:at` `:sample` `:land`, to rebuild the view.

*	**Turns and going places:** `lib/math/quaternion.inc`, quaternions,
	their product and turn of vec3s natives; `lib/nav/`, a graph and its
	routes by A*, paths, and `Nav`, a thing that routes and follows, its
	parts plugins, `docs/lisp/nav.md`. A pilot, a fish, a craft is a Nav,
	not its own steering code.

*	**A Big Thing of Many Parts Is One Bound to What It Is In,** its parts
	in a space of their own, in its own frame, and so on down: world,
	ship, section, solid. What a line or a place meets of many boxes is a
	nest, `lib/nest/`, `docs/lisp/nest.md`: never a loop over the boxes, nor
	a `Collide` only to be asked of, nor a tree of an app's own. A line
	into a frame is `(frame-ray)`. The grid of a `Collide` is for the many small
	things of one space; a body of more than half a cell is on a list met
	with all, so never put a ship's sections or a city's buildings side by
	side in one. One test then turns down all of it, and it is moved, or
	turned, by the one placing. `(Hulls)` in `(Hulls)`,
	`lib/physics/hull.inc`, is that for what a line or a place meets,
	Fleet's `hulls.inc` and Armour's `city_solids.inc`; Fleet's
	`shove.inc` that for things that knock. A part one box fits badly, an
	L, a tapered bow, is a few boxes inside its one, only where it is a
	fifth empty or more, Fleet's `(section-parts)`; a plain one stays one. Never keep or work out bounds
	beside the physics: a body in it has its box, kept as it moves, asked
	by `(:aabb)` `(:aabb_owner)`; Fleet's field remade every section's
	each frame, 7.5 ms, 2026-12-23. A long line is looked for by a thin box
	along it, not the box square to the axes it is in, six times slower.

*	**Physics utilities,** `lib/physics/`, each of use on its own, and
	`Physics` over them, `world.inc`, `docs/lisp/physics.md`, the one
	world an app with things in it stands on: Flight, Space and Water do,
	with no Mover or Collide glue of their own, each told in its app doc,
	`docs/apps/flight.md` `space.md` `water.md`; the library's pages keep
	no app's detail, and their diagrams are `docs/diagrams/physics_*`,
	`collide_grid` and `move_hit`. A Motion scene may have a world, the
	rostrum's `:ros_world`, stepped each tick, its figures following its
	things by `(Body world thing)`; a copy and an I-frame carry it whole,
	so a seek into it is exact, `docs/ai_digest/motion.md`. `collide.inc` finds what
	touches, `docs/lisp/collide.md`. `move.inc`, `Mover`, is the one way a thing
	moves: its velocity, kicks taken up at a rate, shoves eased in, of boxes
	that meet several at once no more than the most each way, and not up
	out of loose ones for one slower than its `:settle`, drag
	toward still or a flow, a steady acceleration, a top speed, following
	another, aligning to where it faces, hits between two by their masses,
	a step of all of them, `docs/lisp/move.md`. A Nav or an app steers, a
	Mover moves; no app moves a thing its own way, nor jumps it out of
	another. A thing's bound is baked of its mesh, `lib/physics/bake.inc`,
	never given by hand; the world holds a thing's tumble, `(:hold)`, and
	keeps its bounds and boxes itself as it refiles, natively. `Physics`
	is things of kinds, `(:add)`; a handler of two kinds, `(:on)`, told
	`(a b way depth stands)`, no solver; senses, a ball round a thing,
	`(:sense)`, whose pairs are told, gathered flat into one nums,
	`(:gather)`, or kept, a nums of what is in it, `(:keep)`; fixed things
	in groups, `(:fix)` `(:unfix)`, a chunk of a static world; `(:info)`,
	what a thing carries, a thing of no shape a place; and looks,
	`(:near)` `(:within)` `(:cast)` and `(:view)`, what an eye sees. A
	look gives a fixed thing by its body's number in the Collide, not a
	thing's: never hand it to `(:aabb)` `(:bound)` `(:kind)`, which take
	things; look for fixed things by a mask of their types apart. Two
	asleep never meet, so no flag says a contact has ended: the app knows
	it as it moves or removes a thing. An app asks the world what is
	near, in a blast or in the frame, and never scans its own things for
	it. The library is the broad phase and the push apart of what meets;
	it solves no contact, damps no spin, knows nothing of balance, so
	what an app needs of that, what holds what up, when a thing may
	rest, is its own, run only where it needs it, never laid on every
	app; each body's box is the Collide's, `(. collide :centre)`
	`(:bound)` `(:turned)`, fixed or not. A game rigs what falls and fakes
	the rest cheaply: Armour's narrow phase of touching boxes, hulls and
	tipping, 2026-12-18, looked truer and took a shot from 60 frames a
	second to 28, more awake for longer; it went back to its rules.
	Its rigging, the library `lib/wreck/`, `docs/lisp/wreck.md`, holds what stands as built by cells of a
	mass, not boxes: a wall on the wall under it, a floor on its walls and
	carrying nothing, the weakest storey of a mass dropping all over it at
	once, as one thing, an island, no body of the world, its meshes kept
	by the GPU and drawn so far down by a shader's input, crushed a storey
	at a time from its foot as it lands: thousands woken each to fall for
	itself ripple, cost and mostly go to dust in the air (2026-12-19). A
	whole partly over a gap is opened into its parts. Rubble is held
	by what is under it and tipped once; never hold rubble that has
	nothing under it because it did not fall, it hangs in the air when
	what it touched moves on. Support is a question of the chain
	down to the ground, not of what is near: asked of neighbours a layer a
	step, a clump hangs and crumbles from its foot up, pieces sleeping on
	what is itself about to fall. Keep what each thing at rest lies on, and
	as one goes let go all whose last hold it was, on up, in the one step;
	no search, no narrow phase. In space nothing is under anything: what is
	held is what is joined to an anchor two ways, bridges found by one walk,
	`(wreck-walk)`, the table of which cell joins which made once a shape,
	`(wreck-joins)`; the walk is by a stack of its own, no recursion, and
	7.5 ms of Lisp was 0.2 (2026-12-23). What is worked out to hold a storey is kept
	for the storey, and let go of as a cell it goes by is lost, not worked out
	again for each part that asks. A cap of one thing a step, or of so many ms
	a frame, is minutes at a low frame rate: go by the step's length.
	Under is not beside: a wall whose
	foot is a little lower than a thing's does not hold it. One that will
	not fall when it should, pinched or caught by an edge, is broken, not
	held nor asked on and on. Rocking slowly counts toward rest, it never
	starts the clock again, or a teetering piece is awake for ten seconds.
	A whole fallen breaks as it lands, or goes
	to dust if there is no room, never kept to break on a pile later:
	hundreds made at rest in a pile kept frames at 20 ms for half a
	minute. Measure with a bench of set shots over several buildings,
	cost and what looks wrong, before keeping a rule.
	With no floor, `(:floor :nil far)`, and no pull, what is loose drifts
	on, never rests, and is gone so far off; a section of one leaf is that
	leaf at once. What must not be broken is `(:spare keys)`, and what is
	flown through `(:take)`. In Fleet all that is built is a vessel, a list of
	sections, `apps/demos/fleet/vessel.inc`, a mass each, held by what they
	touch; a new class of ship is a file of the yards' parts, `yard.inc`,
	and a row in each table of `ships.inc`, and the wreck, the batteries, the
	drawing and the tests are had for nothing. What its design never
	changes, its tree and its joints, is made the once, as sections alike
	are, not as it is first hit: 55 ms to 11 (2026-12-23). A thing of many
	lists, maps and arrays is kept or sent by `lib/motion/iframe.inc`'s
	writer and reader, which take any: 25 MB read in 54 ms.
	The broad phase is a grid, all in VP,
	made by a counting sort before each sweep; the sweep walks each due
	body's own cells, tests boxes then how far both reach then bounds,
	and gathers, keeps and bounces what it finds itself: only a pair with
	a handler comes back to Lisp. A world's cell is several times the size
	of most of its things, never smaller to part a crowd: a body is filed
	and looked for in every cell its box covers, so in Armour's rubble,
	pieces of 1 to 3 m, 750 moving, a sweep was 3200 us at 2 m cells, 1490
	at 4, 1060 at 8 and no less at 12 (2026-12-19). The sweep is then a
	tenth of such a step, the handlers in Lisp of pairs that touch, some
	3 us each, most of it. A mesh made by a child of a farm is baked
	there, `(bake-mesh)`, the shape sent with it. The sound of a bump is
	by `Touches`, `lib/physics/touch.inc`: only as a new thing comes in to
	what a body touches, never as one goes. The heavy parts are natives
	of `lib/physics/lisp.vp`: `move-step`, `move-hit`, all of the Mover's
	`:hit`, `move-attract`, the pulls of a step, `move-flock`, what a
	flock steers by, of a kept sense; `collide-file`, the grid,
	`collide-pairs`, the sweep, `collide-look`, `collide-within`,
	`collide-cast` and `collide-view`, the looks, a cast in pieces of
	four cells, the nearest first, done at the first its best is met in,
	so a long ray costs what is near it, `collide-meet`, `collide-extent`,
	`collide-turns`. Its macros share one frame, each structure on the
	one before, `meet`, `pairs`, `grid`, `hit`; a new native that needs
	the grid binds it by `(grid-bind)` `(grid-read)`, a Mover by
	`(hit-bind)`. The sums of a quaternion, its product and its turn of
	a vec3, are `(quat-mul-sums)` and `(quat-v3-rot-sums)` of
	`class/doubles/class.inc`, generators on the caller's registers, the
	one source of the `:doubles` methods and of every native; and what a
	binding asks of a doubles it is given, its class and length, is
	`(doubles-vec)` there: a native calls those, never its own copy.
	`lib/physics/lisp.vp` is one of the boot id's files:
	after a change to it, `make all boot` and the members started again.
	A native that walks many things and needs something only Lisp knows of
	one, an app's `(:height)`, whether it is in view, stops there, says
	what it wants, and is called again from where it stopped, its place in
	a nums given it: `(wreck-move)`, `lib/wreck/lisp.vp`, 2026-12-20. Bound
	what it asks, as the ground's height kept with how steep it may be, and
	it stops for few. And a pair of kinds the sweep handles itself is done
	as it is found, one with a handler after the sweep, so moving one kind
	of several from a handler to the sweep changes the order, and the bits.
	Time a section with `(time-add)` round it before making it VP: a
	profile that wraps each function puts its own cost on what calls the
	most, and hid that Armour's carry was mostly walls that shake.
	What VP does has no Lisp of it beside: each is held by a test to what
	the Lisp it took over gave, those answers written in the test
	exactly, the pairs to every pair asked by hand, and a native that
	took over Lisp is run beside it on random input, every number the
	same, before the Lisp is deleted. A branch a candidate takes half the
	time costs more than the sums it saves: in a loop over candidates,
	work out all of a test and branch once.

*	**A kernel takes as long as its longest thread,** however few it has:
	cut a long loop into parts, an index each, and have who uses them add them
	up; `+part` of `lib/language/sizes.inc`, 5 to 13 times as quick. A chain of
	kernels is one `(gpu-batch)`, never a dispatch each. What the sums of a
	model should be is its published source, written out plainly and each
	step held to it, before any is made fast; guesses at why a kernel is slow
	were wrong three times in one night, 2027-01-02, and each was cheap to try
	alone, a scratch kernel on a buffer of random bytes.

*	**How a function is found** (`sys/load/class.vp`): `:bind` asks
	`:search`, which walks the node's function list from its head, a
	pathname compare each, and loads the file only on a miss; a load is
	pushed on the head, so the newest copy of a name is found first. A
	loaded function is never freed, and its block is sealed, W^X, so its
	header can not be written. `ffi` binds once, as its file is imported,
	and the Lisp function keeps that address. So a native rebuilt while a
	run goes is taken by what imports after only where the node loads it
	again; nodes that loaded it keep their copy. Each step of a training
	is a new farm, its children importing afresh. A change swapped into a
	running training is proved to give the same bits first, and swapped by
	a rename, never a copy over a file a child may be reading.

*	**`float`, `floats`:** 32 bit IEEE singles, a double's protocol at the
	width of a GPU, worked in 32 bits. A `floats` element is 4 bytes.

*	**Predicates:** `(fixed? x)` asks if x can do what a fixed does, so is
	true of a double and a float; `(double? x)` is true of a float. The
	`??` form asks the exact class, `(double?? x)`. A signature in capitals,
	`'(:DOUBLES)`, is that class exactly; lower case, any under it.

*	**Names:** a kind takes the letter of its VP ops: `f` a single, as
	`vp-add-ff`, `d` a double, `q` fixed point, `i` an integer. So
	`:sys_math` has `f_sin` `d_sin` `q_sin` `q_intersect`, the conversions
	`n2i` `n2q` `n2d` `n2f`. A new numeric routine or name takes its letter
	so. `+double_pi` `+double_hpi` `+double_2pi`, `+float_` the same, and
	`+double_1/3` are in `lib/consts/numbers.inc`, which `lib/math/vector.inc`
	imports; any other is written as it is, `1d` `0.5d`.

*	**`nums-` and `vec-`** (Chris, 2026-12-08): `nums-` is the natives,
	`nums-add` `nums-dot` `nums-scale`, bound by `ffi`, each of one class
	of vector; `vec-` is the user's layer over them, polymorphic, the
	macros and functions of `lib/math/vector.inc`, `vec-add` `vec-norm`
	`vec-dist` `vec-collide-lines-2d`, any kind of number vector, a macro
	being its `nums-` call. Write `vec-` in apps and libraries. The VP
	code generators of the nums classes' loops are `nums-loop-until`
	`nums-reduce` and the like, `class/nums/class.inc`. The
	VP's own `vec-` macros went 2026-12-08, which freed the name.
	The last arg of `nums-add` and its like, `[nums]`, is where the answer is
	put, not one more to add: `(nums-add a b c)` is `a` and `b`, written over
	`c`, and if `c` is a `(const)` it is another number from then on. Chess's
	room went dark by it, 2027-01-01. Three are added by two calls.

*	**Mixing:** a method reads its argument's value as its own kind, so a
	double and a float mixed in one sum is garbage. Constants match the
	kind of the vector they meet. Every vector of a `nums-` op, the one
	it writes to too, is of the one class, or it is an error: only
	`nums-convert` takes two kinds. A new native that takes vectors
	checks that, a floats' elements are half the size.

*	**An empty vector is an error** to every `nums` op, by design: no
	identity is assumed, as `(+)` and a `reduce` of nothing with no start
	are errors. Code that can hold an empty vector, a pool layer's
	biases, passes it by, as `nn-clear` does.

*	**`=` is IEEE, `eql` is the bits.** Of doubles and floats `=` and the
	order compares are the CPU's: `(= -0.0 0.0)` is `:t`, and a NaN is
	not `=`, `<` nor `>` anything, itself too, only `/=`. `(eql -0.0 0.0)`
	is `:nil` and a NaN is `eql` itself, as a map's key must be. A number
	scaled by 0 keeps its sign, a negative one is -0.0.

*	**Conversions:** `(n2i x)` is the fastest and has no rounding mode: a
	`fixed` goes down, `(n2i -5.9)` is -6, a `double` toward zero, `(n2i
	(n2d -5.9))` is -5; apply `(floor)` or `(ceil)` first when the direction
	matters. `(n2q x)` to fixed, `(n2d x)` to double, `(n2f x)` to the
	nearest float. Each passes through a number already exactly of the
	kind.

*	**A real written `1.0` is a fixed,** and a vector takes an element's
	bits as they are: `(doubles 1.0 2.5)` is two tiny doubles near 0, not 1
	and 2.5. A doubles is made of doubles, `(doubles 1d 2.5d)`; a test of a
	native given `1.0` tests nothing.

## Subsystems & Architecture Reference

### Shared Memory (SHMEM) Link Protocol

Independent ChrysaLisp instances communicate over shared memory using
`sys_link` ring buffers:

*	**Negotiation Towel:** Nodes race to write their `node_id` into the
	`host_a` field of `chan_1`. After `(task-sleep 100)`, the surviving ID
	becomes the owner (transmits on `chan_1`, receives on `chan_2`). The
	other node writes to `host_b` (transmits on `chan_2`, receives on
	`chan_1`).

*	**Buffer Slot Statuses:** `lk_chan_status_ready` (free),
	`lk_chan_status_ping` (routing heartbeat), `lk_chan_status_frag`
	(message data fragment), and `lk_chan_status_skip` (buffer wrap marker).

### Service Names & Their Scope

A service is declared with `(mail-declare mbox "Name" "info")` and found with
`(mail-enquire "Name")`. The first character of the name sets how far it is
seen:

*	**`@Name`, system wide:** seen by every node of the one machine, the
	one "system". `@Lock`, `@Net`, `@Audio`. Each machine in a cluster has
	its own, so `(mail-enquire "@Lock,")` only ever finds this machine's.

*	**`*Name`, global:** seen by every node of every machine linked into the
	cluster. `*Chat`.

*	**`Name`, local:** no prefix, seen only on the node that declared it.
	`Terminal`.

**Asking a service is `(mail-ask service request [timeout_us])`**, never a
mailbox, a send and a timed read written out: every request starts with
`(netid reply_id)` and it fills that in, so a request sets its type and its
own fields only. `:nil` if the service is `:nil` or does not answer. Who is
said as a name is `(mail-entries name)`, `((mbox system info) ...)`, never an
entry `split` at its commas; the first a child is told is `(child-said)`.
All in `sys/lisp.inc`.

### Distributed JIT Compilation Pipeline

A shader's native is assembled at run time under a lock on its obj path,
`jit-native` in `lib/asm/jit.inc`: `(lock-claim-rpc obj)`, then if `(age obj)`
is 0 its VP saved, `vp-compile`d and translated `(within-compile-env ...)`,
the `ffi` bind under the same lock, `(lock-release-rpc obj)`.

### Streams Through a Pipeline of Stages

`lib/streams/stages.inc` chains stage tasks, each a stream to a stream,
pinned to this node: `stages-load`/`stages-save` for a pixmap (CPM, PNG,
JPEG), `stages-run` for ends that are stages (sound), and for a caller at
the start, `stages-write stream stages` -> `:nil | (out done)`, written to
as it goes, `out` let go of to end it, `done` sent `:t` once the last stage
has written all. Every wait in it is for `+stages_patience` only, and the
caller waits on `done` so too, `mail-read-timeout`: a protocol that ends of
inactivity, as every one must (the `chrysalisp-net-testing` skill's Rules
Of Distributed Code). The stream may be a file or a `string-stream`, a
memory sink: Drive's training records each measure race so, lz4 to
memory, `apps/demos/drive/train_child.lisp`. A small file read back needs
no pipeline: `lz4-decompress` to a `string-stream` in the task itself, as
Drive's live mode does, and nothing to wait on.

A mailbox id read from a message is a `:netid`, a str that `eql` holds
apart from a plain `:str` of the same bytes, a `slice` of one say: compare
them as `(cat "" id)`. `lib/task/watch.inc`'s leave never matched so till
2026-12-07.

### SQLite Databases

`lib/sqlite/` reads and writes SQLite files both ways, `docs/lisp/sqlite.md`:
`sqlite.inc` the API, `(sql-open)` `(sql-select db t :where fn ...)`
`(sql-insert)` `(sql-tx db thunk)`, `sql.inc` SQL text over it, a subset
that refuses the rest by name. A commit makes again only the b-trees of the
tables changed, with their indexes, so it costs the size of those tables,
and writes in place only the pages whose bytes differ, each kept first in
SQLite's own `-journal`, synced, two `(pii-fsync)`s a commit: batch changes
in `(sql-tx)`. A tree made again lands on its own pages in the order its
builder takes them, `(sqlite-tree-order)`, so a row changed and as long as
it was is its leaf and page 1; one longer or shorter repacks the leaves
after it. Its format facts, the journal's too, are settled by files the
host's `sqlite3` made, `tests/db/data/`, `hot.journal` one it left cut
short, never by memory: Apple's build keeps 12 bytes at each page's end, the
spec it came from had the header and page types wrong, and a memory of
the journal can be of the WAL's. A crash is made with `sqlite3`'s
own cache spilling, `PRAGMA cache_size=2` and the process killed inside a
transaction: the file then holds pages of it and the journal is hot. Anything checked against `sqlite3` is checked by `sqlite3` on
the host, its integrity check and a dump, outside the suite, which can not
run it; of a copy, as `sqlite3` given `misc.db`, a WAL file, leaves a
`-wal` and a `-shm` beside it. A function given a caller's function, a
`:where`, names its own locals `sqlite_`: the caller's lambda finds them
first, by dynamic scope. Its natives, `lib/sqlite/lisp.vp`, are the record
both ways, the index keys and a level's cells, where a profile of each
function found the time. To profile a library so, read its files with
their `(env-push)`, exports and `(env-pop)` taken off, each by a `(repl)`
at top level, after a `(redefmacro defun ...)` that wraps each body in
`(time-add)`; `(time-report)` then gives each function's time with its
callees' and its count, about a microsecond a call more, so time the few
that lead again unwrapped.

### Two-Pass GUI Layout System

GUI rendering executes in two deterministic passes:

1.	**Constraint Pass (`:constraint`):** Over `(. this :flatten)`, which
	gives children before their parent, so bottom-up: each view's least
	size from its children's.

2.	**Layout Pass (`:layout`):** A `reach` of that same list, so parents
	first, top-down: each parent sets its children's bounds.

*	Flags like `+flow_stack_fill` and `+flow_down_fill` use `lastw` and
	`lasth` to absorb remaining container dimensions.

## File & Naming Conventions

*	`.lisp`: Executable ChrysaLisp programs.

*	`.inc`: Library files included via `(import ...)`.

*	`.vp`: Virtual Processor assembly source.

*	`.tre`: Application configuration and state trees.

*	`class.inc`: VP assembler include definitions (`(include ...)`).

*	`class.vp`: VP assembler method implementations.

*	`lisp.inc`: Lisp FFI bindings and Lisp versions of VP structures.

*	`lisp.vp`: VP implementations of `:lisp_xxx` static primitives.

*	**Identifier Naming Rules:**

	*	**Functions and Macros:** Kebab-case with hyphens (`foo-bar`). ONLY
		callable code (functions and macros) may use kebab style.

	*	**Variables and Parameters:** Snake_case with underscores (`foo_bar`).
		NEVER use hyphens in variable or parameter names.

	*	**Constants:** Plus prefix (`+foo_bar`).

	*	**Globals:** Asterisk-wrapped (`*foo_bar*`).

	*	**Properties and Keywords:** Colon prefix (`:foo_bar`).

	*	**Checked:** `check -c names` finds a `_` in the name of a function
		or a macro, a `-` in a parameter or in a variable a `(defq)` or
		`(setq)` makes (not one given a callable), and camelCase anywhere.
		Capitals are not faults: a class and what makes one (`Tween`), an
		acronym (`PNG-load`), a flag letter (`opt_C`). A VP function's name
		is a path and is not looked at.

*	**Prebinder Constant Evaluation & AST Substitution (`+xxxxx` and `''(...)` vs `'(...)`):**
	In the prebind stage of the REPL, any symbol beginning with `+` (`+xxxxx`) is evaluated in the current environment, and **what it evaluates to is directly substituted into the AST**:
	*	For numbers/atoms (e.g. `(defq +width 32)`), the atom `32` is substituted directly.
	*	For data lists, if defined with a single quote `(defq +my_list '(1 2 3))` or unquoted `(defq +my_list (list 1 2 3))`, `+my_list` evaluates to the raw list `(1 2 3)`. When this raw list is directly substituted into the AST, it forms an unquoted list `(1 2 3)`. At runtime, the evaluator interprets the first element `1` as a function call, failing with `not_a_function ! Obj: 1`.
	*	Therefore, constant lists must always evaluate to a quoted form: use double quotes `(defq +my_list ''(1 2 3))` for pure literals, or quasiquote `(defq +my_list `'(,+item1 ,+item2))` when referencing symbols. Prebind evaluates these to `'(1 2 3)` (i.e. `(quote (1 2 3))`), substituting the `(quote ...)` form into the AST, which evaluates at runtime to the literal data list.
	*	A table that is **worked out** is made by a function above it, `(defq +hull_keys `',(hull-keys))`, so it is made the once, as the file is read, and laid in. Never put the working out itself after the comma: expand and prebind do not go inside a quasi-quote, so a `(const f)`, a `(#)`, a `cond` there is a macro not expanded, and fails, `(bind (param ...) seq) not_a_sequence`, Obj the `#map` (2026-12-26). And not a plain list turned into the table each time it is used.
	*	The same substitution makes a new `+name` that is already a constant somewhere the app imports, a library's, its value in the `defq` that was to define it: the `defq` fails at load, `(defq sym val [sym val] ...) not_a_symbol !`, the whole `defq` shown and nothing of which name. Before a new `+name`, `grep -rn` it in `lib/`, `gui/`, `sys/` and the app's imports, and the other way, a library's or an app file's new `+name` in all that import it: a bench that loads only the one file does not see it, nor do `check` and `forward`. A `+shade_none` tried in Space was `lib/gpu/shade.inc`'s (2026-12-02), a `+crush_most` in Armour's `wreck.inc` its `app_impl.lisp`'s (2026-12-19). A function's name the
		same, "Function override !" as the app is opened: a `(gun-shot)`
		new in `lib/gpu/charge.inc` was Armour's own already, and only
		Armour, not touched, would not start (2026-12-22). After a new
		name in a library, start every app that imports it.

## Direct REPL Access (`lisp -r`)

The `lisp` command (`cmd/lisp.lisp`) has a `-r` / `--repl` option that reads
the remainder of the command line into the REPL. Use it to try raw ChrysaLisp
code, check a primitive's behaviour, or verify a snippet before putting it in
source or documentation:

`echo "lisp -r (print (* 123 456))" | ./run_tui.sh -n 1 -f`

*	`./run_tui.sh -n 1 -f` — single node, TUI only.

*	`./run.sh -n 1 -f` — single node GUI, with a TUI attached to the host. Use
	this when the code depends on GUI classes or libs, which only exist in the
	GUI boot image. A View tree built this way can be dumped to a file with
	`(ui-save stream view)` for inspection (see the `chrysalisp-gui-apps`
	skill).

*	Several forms can follow `-r`; they are evaluated in order in the `lisp`
	command's `main` environment. Output must be explicitly `print`ed. An
	error prints as `Error: ... !` with the offending object.

*	**Use `{}` for strings on the command line.** `{...}` and `"..."` are
	identical string constructors, but the command line parser strips double
	quotes, so `(print "hello world")` fails with `symbol_not_bound`:

	`echo "lisp -r (print {hello world})" | ./run_tui.sh -n 1 -f`

*	`(read)` does escape processing inside both string forms, so `\n`, `\t`,
	`\\` and `\q` (a double quote) all work inside `{}`. Use `\q` when a
	snippet needs a double quote character. Single quote the host shell
	`echo` so the backslashes reach the TUI:

	`echo 'lisp -r (print {a\tb\nc \qquoted\q})' | ./run_tui.sh -n 1 -f`

*	To run a script file use `-r` with an import, so the command exits when
	done: `lisp -r (import {tests/scratch/probe.lisp})`. A bare
	`lisp file.lisp` imports the file and then waits in the stdin REPL.

*	`import` reads a file a form at a time as it runs it, not whole first:
	a file edited while a run is still in it, a long training run whose
	last form calls its main, is read on from the old place in the new
	text, `symbol_not_bound` of half a word once the main returns
	(2026-12-05, `apps/demos/drive/train.lisp`). Edit nothing a running
	run imports, or the children its farm starts afresh will import. A
	long run is best a file that only defines, its run called once it is
	all read: `train_task.lisp` imports `train.lisp`, then `(train-run)`.

*	Start with one simple expression and build up. Do not batch many untested
	snippets into one run.

*	Keep `(env-push)` / `(env-pop)` balanced within a snippet.

*	For anything longer than a line, write a script in `tests/scratch/` and
	run it with `-s` instead (see the `chrysalisp-tests` skill).

## Building & Binary Verification

With the full TUI environment accessible via piped stdin or interactive
sessions, developers and LLMs have direct access to the standard ChrysaLisp
`make` command (`cmd/make.lisp`) and all its options:

*	`make` — incremental compile of modified host `.vp` files.

*	`make all boot` — recompile all host `.vp` files and regenerate the native
	boot image (`obj/<cpu>/<abi>/sys/boot_image`,
	`obj/arm64/ARM64/sys/boot_image` on Apple silicon).

*	`make it` — canonical full multi-platform rebuild of all target platforms,
	the natives (`AMD64`, `WIN64`, `ARM64`, `RISCV64`, `LA64`) and `VP64`, all
	in the normal mode. Also regenerates reference documentation under
	`docs/reference/`.

*	There are two builds, `*build_validate*` says which. Normal, `:nil`, the
	default, has every error check. `validate`, `:t`, adds more checks as it
	runs, heap patterns, guard words, dead objects; `make it validate`, `make
	all boot validate`. Functions of the two modes mix: `make validate` with no
	`boot` works, but the heap's checks are the boot image's, so want `boot`.
	There is no release mode. The VP of a build is kept in
	`obj/vp/` or `obj/vp_validate/`.

*	`make vp` — the VP64 emulator image alone.

*	`make` and `make all` build the host's platform only. The VP of a
	file is made on the way to any platform's code, but VP64, the
	emulator's, is a platform of its own, `obj/vp64/VP64/`: a node run
	`-e` wants `make vp`, or `make platforms` for every one. A node
	running from before a build keeps a function it has loaded: a
	`wrong_types` listing a function's old arguments is that, or a
	platform not built, and a restart or the build mends it.

*	`trace` (`cmd/trace.lisp`) lints the VP of a normal build, `files
	obj/vp/ | trace -i -l`, the apps' too once `make apps` has built
	them. `lint` does the builds and the trace and `relies` in one go.

*	`make docs` — scan source files and regenerate all Markdown reference
	documentation under `docs/reference/`.

*	`make apps` — recompile GUI and desktop applications.

From the host shell or automated tool invocations, pipe commands directly to
`./run_tui.sh -f` or `./run.sh -f`:

*	**Native Boot Image Rebuild:**

	`echo "make all boot | time -s" | ./run_tui.sh -f`

*	**Full Multi-Platform Rebuild (`make it`):**

	`echo "make it | time -s" | ./run_tui.sh -f`

*	**Binary-to-Binary Verification & Diff Testing:**
	A reference copy of `obj/`, `/tmp/chrysalisp_obj_ref/`, is used to verify exactly
	what binaries changed across builds and to confirm that the VP64 emulator
	(`-e`) produces bit-for-bit identical output to the native host:

	1.	Build all platforms natively with `make it`:

		`echo "make it" | ./run_tui.sh -f`

	2.	Sync `obj/` to `/tmp/chrysalisp_obj_ref/`:

		`rsync -av --delete obj/ /tmp/chrysalisp_obj_ref/`

	3.	Rebuild under the VP64 emulator:

		`echo "make it" | ./run_tui.sh -e -f`

	4.	Verify bit-for-bit identity using host `diff`:

		`diff -r obj/ /tmp/chrysalisp_obj_ref/`
