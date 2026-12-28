# ChrysaLisp VP Assembler Guide

Part of the `chrysalisp` skill. Read this in full before writing or changing a
`.vp` file.

## Contents

*	[Register Architecture](#register-architecture)

*	[VP Method Definition Boilerplate](#vp-method-definition-boilerplate)

*	[Generated Function Headers (`gen-create`, `gen-type`)](#generated-function-headers-gen-create-gen-type)

*	[The `assign` Macro & Frames](#the-assign-macro--frames)

*	[Field Helpers & Sorted Memory Transfers (`load-fields`, `save-fields`, `assign-fields`)](#field-helpers--sorted-memory-transfers-load-fields-save-fields-assign-fields)

*	[Hot Loops](#hot-loops)

*	[Symbols, Registers and Slots](#symbols-registers-and-slots)

*	[Lanes, `vp-simd`](#lanes-vp-simd)

*	[Calling Conventions & Register Introspection](#calling-conventions--register-introspection)

*	[Systematic VP Lowering Workflow](#systematic-vp-lowering-workflow)

*	[Declared Trashes, And What May Lean On Them](#declared-trashes-and-what-may-lean-on-them)

*	[Entry And Exit](#entry-and-exit)

*	[Push, Pop And Alloc](#push-pop-and-alloc)

*	[`sys/math` And Its Contract](#sysmath-and-its-contract)

*	[Loops Over Things That Are Let Go Of](#loops-over-things-that-are-let-go-of)

*	[The Shape Of Structured Code](#the-shape-of-structured-code)

*	[A Slot Is Memory, And No Passes](#a-slot-is-memory-and-no-passes)

*	[Every Load And Store Naturally Aligned](#every-load-and-store-naturally-aligned)

*	[Calls Through A Pointer](#calls-through-a-pointer)

*	[A Walk Back Along The Classes](#a-walk-back-along-the-classes)

*	[Boot Image Functions Run From The Image](#boot-image-functions-run-from-the-image)

*	[A New Native And Its `ffi`](#a-new-native-and-its-ffi)

*	[Validate Functions Mix](#validate-functions-mix)

*	[VP Ops, The Text Format And The Translators](#vp-ops-the-text-format-and-the-translators)

*	[Two Traps In The Lisp Of The Assembler](#two-traps-in-the-lisp-of-the-assembler)

When writing or modifying `.vp` files, you target ChrysaLisp's register and
execution model.

## Register Architecture

*	15 General-Purpose registers: `:r0` through `:r14`.

*	1 Dedicated Stack Pointer: `:rsp`.

*	16 Floating-Point registers: `:d0` through `:d15`.

*	**ABSOLUTE VOLATILITY (No Callee-Saved Registers):** ChrysaLisp has NO
	callee-saved registers. Any call may trash registers. The `;trashes`
	header above each function is the sole source of truth.

## VP Method Definition Boilerplate

Every method must follow standard boundary and scoping conventions:

(def-method :class :method)
	;inputs
	;:r0 = this (ptr)
	;:r1 = arg (num)
	;outputs
	;:r0 = result (num)
	;trashes
	;:r1-:r3

	(vp-rdef (this arg res))

	(entry :class :method '(:r0 :r1))

	; ... method body ...

	(exit :class :method '(:r0))
	(vp-ret)

(def-func-end)

## Generated Function Headers (`gen-create`, `gen-type`)

`(gen-create :class [name])` and `(gen-type :class)` generate the
`class/x/create` and `class/x/type` functions. They are documented in the
same way as a method, by a header comment directly under the call:

(gen-type :list)
	;inputs
	;:r0 = list object (ptr)
	;outputs
	;:r0 = list object (ptr)
	;:r1 = type list object (ptr)
	;trashes
	;:r1-:r5, :d0-:d15

The doc scanner (`lib/files/info.inc`), `make docs` and `trace` all read
it, and `trace -i -l -w` keeps the `;trashes` line correct. When adding a
class, add these headers too, with `;none` as the trashes, and let
`trace -w` fill it in. Leave the `;inputs` section out of a `gen-create`
header when the class's `:vcreate` is declared with different inputs to its
`:create`, as both map to the one function and the scanner checks each.

## The `assign` Macro & Frames

`(assign ...)` moves registers, memory and constants to registers, and a
register to memory, many at once, in an order that is safe
(`(assign '((:r0 +str_length) (:r0 +str_data)) '(:r1 :r0))`). The width and
sign of a field come from its type, `<field>_t`, so a `uint` field is a
32 bit load that zero extends. An offset that is worked out needs its
width said, `(:rsp (+ slot_rect host_gui_rect_x) i)`. An address is
`(& :rsp slot_x)`, a label's `($ label)`, a function's `(@ path)`.

*	**No Memory-to-Memory or Constant-to-Memory:** `assign` throws for
	either. Go by a register: load it, then store it. A swap of two
	registers in one `assign` is a copy cycle, and throws too.

*	**No conversion.** `assign` moves a value as it is: a 32 bit `i` field
	to or from a single `:fN`, a word to or from a double `:dN`. A single
	and a double, either way, throws; write the `(vp-cvt-fd)` or
	`(vp-cvt-df)`. `(vp-reg-single :d4)` is `:f4`, to load a single into the
	register a double is named by. Nothing in the tree converts a type
	quietly.

*	**A value not wanted is `&`.** An output of a call, or any destination
	of `assign`, written `&` is left where it is: `(call :obj :type '(:r0)
	'(& :r1))`. `_` there is refused, it is a name, not a skip.

*	**A frame is a structure.** A function's frame is
	`(structure slot 0 ...)`, its fields `slot_x`, made by
	`(vp-alloc slot_size)` and freed by `(vp-free slot_size)`. `vp-alloc`
	and `vp-free` round up to whole longs; never put an `(align)` at the end
	of a structure for it, that upsets the packing of objects. A field may
	not be named `size`, nor `fields` in a frame: `slot_size` and
	`slot_fields` are the structure's own, and it throws.

		(structure slot 0
			(ptr this list)
			(uint count))

		(vp-alloc slot_size)
		(entry :class :method '((:rsp slot_this) (:rsp slot_list)))
		...
		(exit :class :method '((:rsp slot_this) :r1))
		(vp-free slot_size)
		(vp-ret)

*	**One frame.** Registers to keep over a call are slots of the frame,
	saved by `save-fields`, never pushed and then a frame made below them.
	A subroutine or callback of its own may have its own frame, a
	structure of another name or `slot` again, or push and pop.

*	**A jump out frees the frame first.** `jump`, `f-jmp`, `s-jump` and the
	like do not free it: load what they take from the frame, `vp-free`,
	then jump. An error path that has no frame yet, before the
	`vp-alloc`, needs none.

*	**Several at once.** Several registers to registers are one `assign`.
	Several slots to or from registers are `load-fields` or `save-fields`
	of `:rsp` (sorted, so arm64 pairs them), and so are several fields of
	any one base, unless that base is also a destination. `entry` and
	`exit` take slots, `'((:rsp slot_this) :r1)`.

*	**Conditions.** A run of `breakif`s is one `breakif` of several
	conditions, any of them breaks. `vpif` and `loop-until` of several are
	all of them. An or for a `vpif` is the branches the other way round,
	or `gotoif`s to the part they lead to. A `vpif` or `elseif` test may use
	registers that are live at the test. `break` and `breakif` leave the
	innermost `switch`, and a `vpif` is one: inside a `vpif` in a loop name
	the loop, `(loop-start 'name)` and `(breakif ... 'name)`, or `goto` a
	label.

*	**Constants.** A fixed point or float constant is its bits,
	`,(logior 0 +fp_2pi)` or `(logior 0 0.5)`. One of more than 31 bits goes
	in a register first, x64 has no larger immediate.
	None goes to memory by itself: `(assign '(0) '((:rsp x)))` does not
	assemble, put it in a register first.

## Field Helpers & Sorted Memory Transfers (`load-fields`, `save-fields`, `assign-fields`)

Defined in `class/obj/class.inc`, `load-fields`, `save-fields`, and
`assign-fields` are essential helpers for loading, storing, and copying
structured fields between memory objects and VP registers:

*	**`load-fields`:** `(load-fields base fields tmps)`

*	**`save-fields`:** `(save-fields base fields tmps)`

*	**`assign-fields`:** `(assign-fields src src_fields dst dst_fields tmps)`

### Why Sorted Memory Transfers Are Critical

*	**Compile-Time Offset Sorting:** Both `load-fields` and `save-fields`
	evaluate the supplied field expressions at expansion time via
	`(map (const eval) fields)` and sort the transfers by ascending memory
	offset using `(sort ... (# (- (last %0) (last %1))))`.

*	**Cache Locality & Streaming Prefetch:** By accessing memory strictly in
	ascending address order, transfers exhibit optimal spatial locality and
	cooperate with CPU hardware streaming prefetchers.

*	**Arm64 LDP/STP Instruction Fusion:** ChrysaLisp's ARM64 backend
	translator features a peephole optimization pass (the `prepass` routine
	in `lib/trans/arm64.vp`). When consecutive VP memory instructions share the
	same base register and access contiguous aligned offsets (e.g. `c` and
	`c + 8`), the translator fuses two separate 64-bit loads into an ARM64
	`ldp` (Load Pair) or two stores into `stp` (Store Pair). Out-of-order or
	interleaved memory accesses prevent the prepass from fusing them, it only
	pairs an instruction with the next. Sorting guarantees that contiguous
	struct fields end up adjacent in `emit_list`, maximizing `ldp`/`stp` pairing to halve memory
	instruction count.

*	**Layout Independence Across Heterogeneous Structs:** When transferring
	data between different structures (e.g. from a network link fragment to an
	IPC message), `assign-fields` sorts the loads by the source structure's
	layout, and then sorts the stores by the destination structure's layout.
	Both operations independently achieve maximal memory ordering and `ldp`/
	`stp` pairing.

*	**Multi-Field vs Single-Field Transfers:** Field helpers are designed
	specifically for multi-field transfers where sorting offsets and
	achieving hardware instruction pairing (such as ARM64 `ldp`/`stp`)
	provides significant performance advantages. For single-field loads or
	stores, field helpers add unnecessary overhead; use direct
	`(assign `(,reg) `((,base offset)))` or `(assign `((,base offset)) `(,reg))`
	instead.

### Practical Usage Pattern

	;copy frag data
	(vp-rdef (msg rx_frag t0 t1 t2 t3 t4 t5 t6 t7 t8))
	(assign {msg, frag_buf} `(,msg ,rx_frag))
	(assign-fields
		rx_frag
			`(lk_frag_length lk_frag_offset lk_frag_total
			,(+ lk_frag_dest +net_id_mbox_id)
			,(+ lk_frag_dest +net_id_node_id +node_id_node1)
			,(+ lk_frag_dest +net_id_node_id +node_id_node2)
			,(+ lk_frag_src +net_id_mbox_id)
			,(+ lk_frag_src +net_id_node_id +node_id_node1)
			,(+ lk_frag_src +net_id_node_id +node_id_node2))
		msg
			`(+msg_length +msg_offset +msg_total
			,(+ +msg_dest +net_id_mbox_id)
			,(+ +msg_dest +net_id_node_id +node_id_node1)
			,(+ +msg_dest +net_id_node_id +node_id_node2)
			,(+ +msg_src +net_id_mbox_id)
			,(+ +msg_src +net_id_node_id +node_id_node1)
			,(+ +msg_src +net_id_node_id +node_id_node2))
		`(,t0 ,t1 ,t2 ,t3 ,t4 ,t5 ,t6 ,t7 ,t8))

*Note:* `assign-fields` enforces `(if (find dst tmps) (throw ...))` at
compile time to prevent accidental destination register clobbering by
intermediate temporaries.

## Hot Loops

A loop with no call in it runs in registers:

1.	Name the registers: `(vp-rdef (buf mask i))`, or say them, `:r5`.

2.	Load what the loop needs from the frame at once:
	`(load-fields :rsp '(slot_buf slot_mask slot_i) `(,buf ,mask ,i))`.

3.	Hand-code the loop using `loop-start`, `loop-until`, `breakif`, and
	raw instructions (`vp-load-rrr-ub`, `vp-add-cr`, etc.).

4.	Save what it changed: `(assign `(,i) '((:rsp slot_i)))`.

5.	A function that may trash few registers saves `:r7` to `:r14` in slots
	at entry and gives them back at exit, and its loops have them all.

6.	If a call inside a loop trashes registers needed for loop control,
	keep loop counters in registers outside the call's `;trashes` set, or
	advance loop counters *before* the call, or keep them in slots.

## Symbols, Registers and Slots

*	*Raw Symbols* (`(vp-load-rcr adr 80 cnt)`): names given to registers by
	`vp-rdef`, `:r0` - `:r14`.

*	*Slots* (`(:rsp slot_x)`): a field of the frame, as any field of any
	base is.

*	*Quasi-Quoted Lists* (`` `(,adr ,cnt) ``): commas evaluate register
	symbols and constants inside an `assign`.

		(structure slot 0
			(pubyte buf)
			(long pos))

		(vp-rdef (buf pos))
		(vp-alloc slot_size)
		(list-bind-args args `(,buf ,pos) '(:obj :num))
		(save-fields :rsp '(slot_buf slot_pos) `(,buf ,pos))

*	*Arguments* (`(list-bind-args args regs types)`): a native's arguments
	out of their list, each to its register by its type, `:num` `:fixed`
	`:double` the value, `:str` the address of its data, `:char` its first
	byte, any other the pointer. A type of `&` is an argument passed over,
	as in a `bind`, with no register for it: `'(:view & :num :num)`. The
	registers are those that are loaded and no others, so of a method's
	inputs with one that is not an argument, `(rest in)` or `(most in)`;
	there is no `&&`. The last of them is what the list is walked by.

## Lanes, `vp-simd`

`(vp-simd op v ...)` is one op over lanes, the elements of an index of
each vector a lane, `lib/asm/vp.inc`. Vectors of values are worked in
registers named by `vp-rdef`, a lane each: there is no stack of registers
for them, the `vec-` macros of `sys/math/class.inc` went 2026-12-08.

*	**A short vector is extended** by its last element to the length of
	the longest, in a copy, the list given left as it was (it was pushed
	onto till 2026-12-08, so a quoted `'(0 8)` in a function called twice
	grew), so one value goes to every lane: `(vp-simd vp-asr-cr
	`(,+fp_shift) `(,x ,y))`, `(vp-simd vp-mul-rr `(,r) `(,x ,y))`,
	`(vp-simd vp-load-rcr `(,p) `(0 ,+long_size) `(,x ,y))`. It is not
	cycled: offsets `(0 8)` against four lanes are `(0 8 8 8)`, so write
	all four.

*	**The lanes are one instruction:** all read, then all written, as
	`docs/ai_digest/vp_simd.md` has it. A register a lane writes is in no
	other lane of any vector, neither written there nor read. The last
	vector is the written one, of every op but a store, which writes none,
	and `vp-swp-rr`, which writes both. `vp-simd` checks it as it emits and
	throws "vp-simd, a register one lane writes is in another !" with the
	register and the vectors; the check costs nothing a build can measure.
	Emitted one lane after another such a block did what its order said,
	which a translator to real lanes would not: a reduction into one
	register, `'(:r1 :r2 :r3) '(:r0)`, is three `vp-add-rr`, and a chain,
	p1 + p2 then p2 + p3 into p1 p2, is two blocks, `(vp-simd vp-add-rr
	`(,x2 ,y2) `(,x1 ,y1))` then `(vp-simd vp-add-rr `(,x3 ,y3) `(,x2
	,y2))`.

*	**A block of VP shared by functions** is a Lisp function that emits
	it, its `vp-rdef` inside it: `(path-line-vectors)` of
	`gui/path/class.inc`. It runs in its caller's environment, so it may
	name the caller's slots, `(:rsp slot_p1x)`, and says which it uses and
	what it trashes in its comment.

*	**Names and lanes put on old code** keep its registers and their
	order where nothing is gained by changing them, `vp-simd` emitting its
	lanes in order, so the VP is the same: `obj/vp/` of the file before
	and after has no difference, which proves the rewrite. It caught a
	`vp-ddef` name `tmp` made `:r2` by `gotoif-lisp-args-sig`, as below: a
	name of a role, `work`, not `tmp`. Where the clarity is worth it the
	registers and the flow may change (Chris, 2026-12-08), a chain made
	real lanes with more registers: then each component still has the
	same ops in the same order, so every number is the same to the bit, a
	trash set that moves is written back and its callers checked, and old
	and new are run side by side on the same input, every number printed
	and compared, as the tests of it may not hold it exactly.
	`lib/physics/lisp.vp` `move-step` is the pattern, a name per register
	by its role over the whole function, a block that uses them for other
	things a function of its own with its own `vp-ddef`.

*	**A lane is of like things, a name is of a role** (Chris, 2026-12-08):

	*	A `vp-simd` is only where every lane does the same thing to the
		same kind of value, x y z, re im, left right, r g b of one sum.
		Terms of a sum that are not alike, a colour's 1.772 cb beside its
		0.714 cr, stay a line each, the sum readable as it is written.

	*	A register may have several names, one for each role it holds,
		two `vp-rdef` of it: a name never outlives its role, so when `cb`
		comes to hold green's part it is called that, not still `cb`.
		Never force a name where none fits: a register that only carries
		an argument for a line or two, at an entry or a call, stays raw,
		and names like `a` to `h` are no better than `:r7` to `:r14`.

	*	A name is given where a role begins, no `vp-rdef` needed: a bare
		symbol as an `assign` destination, its source a register, binds
		that name to the register and emits nothing, `lib/asm/assign.inc`
		`:k`. So a call names what it gives back where it gives it,
		`(call :array :get_end '(this) '(& end))`, and the code after works
		on `end` in the register it came back in: no copy into a register
		named before, made only to have a name for it. An entry names its
		inputs so, and a register takes its new role's name where the role
		changes, `(assign `(,cb) '(green_part))`, `lib/image/lisp.vp`
		`jpg-line-ycc`, a phase of a function its names at its head,
		`media_dct4`. Quoted, `'(& end)`, defines the name; quasi-quoted,
		`` `(,end) ``, uses it. These names go in the one `*func_env*` with
		those of `vp-rdef`, any name: a name bound again, either way, is
		the register last given it, which is how `tmp` became `:r2`.

	*	A method's own registers are named from its declaration:
		`(vp-rdef (this key) (method-input :hmap :search))`, `(vp-rdef (&
		iter bucket) (method-output :hmap :search))`, `class/hmap/class.vp`.
		An entry, exit or call of those names then moves nothing. Name a
		call's result where it lands so, never send it to a register
		chosen first: `(call :array :get_end ...  '(& :r0))` then loads
		off `:r0` cost a copy, `(vp-rdef (& stack_end) (method-output
		:array :get_end))` and loads off `stack_end` none, `gui/path/
		gen_cubic.vp`. Underneath it is the one thing, a `set` of the
		name in `*func_env*` (`assign-dst-type`'s `:k`), the scope of the
		function being made, where the name is then bound. So in a helper
		`defun` the two differ: its `vp-rdef` binds in the helper's own call
		and ends with it, a name an output or an `assign` gives is in the
		function's scope and stays bound after the helper returns. Code
		so named keeps working when a declaration's registers change, the
		names following it, where code of `:r` numbers breaks or copies.
		It is no compiler (Chris, 2026-12-08): what is live over a call,
		what the call trashes and what goes to a slot are still the
		writer's to know.

*	**The algorithm is the portable unit** (Chris, 2026-12-08): a
	micro-compiler, below, with `vp-simd` and `vp-pipeline`, is the way to
	write an algorithm that makes its VP at register level. It is shared
	as a generator, inline, where the caller's own registers are wanted,
	`(media-fft)`, `(canvas-over)`; or wrapped once in a method and called,
	its registers those its declaration gives, `:pixmap :to_premul`.
	Either way the algorithm is one source, and is what is kept, moved
	and reused, not a copy of the code it makes.

*	**The assembler is Lisp, a helper is a micro-compiler,**
	`docs/ai_digest/dynamic_code.md`, read it first. A `defun` that emits
	VP runs as the function is made, handed the caller's registers, and
	makes code for them: one source, a copy fitted to each caller, no call
	at run time, `(media-fft x tw n)` of `lib/media/fft.inc` for two
	functions of other registers, `(path-line-vectors)` for two strokers.
	It may build code as data before any is emitted, a list of forms, and
	work on it: `gui/pixmap/class.vp` `:to_argb32`, `(conv)` works out a
	colour channel's shifts from its masks and gives back its forms,
	`(pipeline)` zips the channels' lists and `eval`s them, the chains
	interleaved.

*	**`vp-simd` or `vp-pipeline`,** both of `lib/asm/vp.inc`: `vp-simd`
	for lanes of one op over like things; `(vp-pipeline chain ...)` for
	work that is not alike, a colour's three sums, each a chain of its own,
	a list of forms written as it reads, `` `((vp-cpy-rr ,col ,sr)
	(vp-and-cr ,mask ,sr) ...) ``, interleaved: the first form of each
	chain, then the second of each, so the work of one fills the gaps of
	the others on the CPU's functional units, and an in-order core has
	other work between an op and the next that needs it (Chris,
	2026-12-08). Each chain must work as if alone, which it checks as the
	forms go in that order: none reads or writes a register another chain
	wrote before it, or it throws. A chain may still read a register first
	and only then use it as its own, a copy of a register to itself not a
	write: `gui/pixmap/class.vp` `:to_argb32`, `(conv)` making each
	channel's chain from its masks, the first user, and `lib/image/lisp.vp`
	`jpg-line-ycc`, blue green and red each a sum as it is written, green
	reading `cr` before red has its register: the order of the chains is
	part of the code, and the check proves it.

*	**Lanes in one register:** 8 bit channels pair up, one op for two
	(Chris, 2026-12-08). Of ARGB, `0x00ff00ff` holds red and blue and
	`0xff00ff00` alpha and green, each with a byte of room above it, so a
	byte times a byte, 16 bits, fits its own lane: one `and`, one `mul`,
	one shift and one `and` blend two channels, `(canvas-over)` of
	`gui/canvas/class.inc`, the blend of `:plot`, `:span_noclip` and
	`:span_row`. A 64 bit register spreads all four 16
	bits apart, `0x00ff00ff00ff00ff`, one multiply for the pixel,
	`lib/gpu/vp.inc`, `lib/crypto/lisp.vp`. Bytes added or halved together
	need no room: `(a & 0x7f..) + (b & 0x7f..)` then the top bits put
	back by `xor` of `(a ^ b) & 0x80..` adds each byte modulo 256, and
	`(a & b) + (((a ^ b) & 0xfe..) >> 1)` is each byte's floor of the
	average. It needs one sum for every channel: a clamp to a byte of each,
	or a coefficient of each, `jpg-line-ycc`'s, is a chain of each,
	`vp-pipeline`d.

*	**A name for a register is a binding in the function's environment,**
	with the traps of any binding (2026-12-08, the lanes put on `lib/`):

	*	Taken already: `(get 'name)` on a fresh node says, but not of the
		assembler's own, `entry` and `call` among them: grep `lib/asm/`
		for its `defun` and `defmacro` too. Names found taken so: `reach`
		`every` `nums` `last` `args` `bits` `floor` `fill` `pad` `sign`
		`num` `code` `bytes` `clear`, and `tmp` as above.

	*	`vp-rdef` in a branch of a `vpif` binds for the whole function,
		not the branch: a branch of registers of its own is a function.

	*	A helper that runs a body lambda, `grid-each` say, runs it in its
		own environment, so a name it binds hides the caller's in that
		body: such a helper's own names take a prefix, `cell_`, `run_`.

## Calling Conventions & Register Introspection

*	Inspect register contracts dynamically at compile time:

	*	`(method-input :class :method)`: Returns expected input registers.

	*	`(method-output :class :method)`: Returns output registers.

*	**Dynamic Call Mapping:** Pass `(method-input ...)` directly to `vp-rdef`
	to bind argument aliases without hardcoding volatile registers:

	(vp-rdef (cp_src cp_dst cp_len) (method-input :sys_mem :copy_to_ring))

	Assign loop state into these argument aliases immediately before the call.

*	Preserve live state across calls in slots of the frame, or by
	`(vp-push reg)` / `(vp-pop reg)` where there is no frame.

## Systematic VP Lowering Workflow

Follow this 7-step discipline when designing VP routines:

1.	**Draft the Algorithm:** Specify control flow and data transitions.

2.	**Identify Call Boundaries:** Enumerate every sub-call in the logic.

3.	**Inspect Call Contracts & Trashed Sets:** Review `;trashes` and
	`(method-input ...)` for each dependency.

4.	**Evaluate Stack Spill Necessity:** Check if persistent state can fit
	in registers above the trashed set, avoiding stack manipulation.

5.	**Map Variable Lifespans:** Group variables into persistent (must
	survive calls) and ephemeral (local to call intervals).

6.	**Formulate Compact `vp-rdef` Mappings:** Assign persistent state to
	safe registers and reuse volatile low registers across intervals.

7.	**Registers or Slots:** Keep state in registers when it fits
	there; give the function a frame of slots when it must live over
	calls.

## Declared Trashes, And What May Lean On Them

What a function trashes is in the `;trashes` line of its comment, written by
`trace -w` from a build, never by hand. Not in the `(dec-method)`. A call by
the vtable may trash what any class called so does.

*	**Never make a function trash more than it does.** Hand-tuned callers
	lean on what it leaves. To trash less is always safe.

*	**The rare path pays.** A declaration is of the worst path through a
	function, and every caller pays for it on every path. Where the worst
	path is rare, a grow, a refill, a last reference, have that path push
	and pop what it uses beyond the common path. `:obj :destroy`,
	`:array :set_cap`, `:stream :read_char` and `:sys_task :sleep` do. A
	deref trashes `:r0` to `:r2`, a push to an array only what it gives
	back, a read of a char two registers.

*	**`lint` means two things.** No function trashes more than is declared,
	`trace -l`, and no function reads a register after a call declared to
	trash it, `relies`. Both must be clean. `relies -s` is the other way
	round, a register saved round a call that leaves it: a tool, not in
	`lint`.

*	**`trace -w` is one go**, `files obj/vp/ | trace -i -l -w`, then
	`lint`. If it ever says the same thing twice, the class database was
	taken as fresh when it was not: `(database-stale?)` in
	`lib/files/info.inc`.

*	**A call by the vtable** goes through `:r14` unless it is given another.
	Give one only having looked at the trashes comments of the method, of
	every class called so. `relies` says if a register is read after a call
	that went through it.

*	**A change of task keeps nothing** but what the translator needs for
	its stack. `:sys_task :sleep` and `:sys_mail :read` push their caller's
	registers round it. `:suspend` and `:defer` trash all.

## Entry And Exit

`(entry ...)` and `(exit ...)` tie a function to the registers its
`dec-method` declares.

*	Every method has an entry, and an exit at each return, `'()` where it
	takes or gives nothing. One that ends by a `jump` needs no exit.

*	A callback inside a function uses the callback's own declaration,
	`:sys_task :task_callback`, `:hmap :each_callback`, `:array
	:sort_callback`. A local subroutine reached by `(call 'label ...)` uses
	the one argument form, `(entry '(...))`, `(exit '(...))`, mapping `:r0`,
	`:r1` in order. One reached by a raw `(vp-call 'x)`, or working on the
	registers of the function round it, is private and needs neither.

*	**An entry takes an input only to where the code after it reads it.**
	Never have the entry move an input to a slot or another register and
	then go on reading the declared register: change the declaration and
	that breaks, where an honest entry would emit one more copy. If both
	the register and a saved copy are wanted, the entry names the register
	and the copy is a plain `assign` after it. A register passed as it is to
	an input the callee does not read is right.

*	**Let entry, call and exit do the moving.** Each has `(assign)` built
	in to hold to the declared contract: `(entry)` from the function's
	inputs, `(call)` into the callee's inputs and out of its outputs,
	`(exit)` into the function's outputs. Name the sources and the
	destinations in their lists; never assign into a callee's input
	registers before a call, out of its outputs after it, or into the
	function's outputs before its exit, by hand. Plan the function's
	registers by what the declarations say, the ins, outs and trashes as
	documented, taken as true, so those built in assigns are no copies at
	all; `(method-input)` and `(method-output)` give them at compile time.
	Entry, call and exit are the helper that keeps the code right if a
	contract changes a little, not a reason to ignore it: a plan that
	makes them copy is extra work.

*	**An exit is `(exit ...)`, then `(vp-free ...)` if there is a frame,
	then `(vp-ret)`**, in that order.

*	The argument checks, `gotoif-lisp-args-len`, `-sig`, `-match`, `-type`,
	take a register or a `vp-rdef` name, the one the args are in when the
	check runs: check before the args are moved, with the entry
	`'(:r0 :r1)`, and move them after.

*	`-sig`, `-match` and `-type` leave their answer in the name `tmp`,
	which they bind to the register it comes back in, `:r2`, whatever
	`vp-rdef` gave `tmp`: `(call ... '(& tmp))`. A value kept in `tmp`
	after one is lost at the next call that loads `:r2` with an argument,
	and a node dies as it starts with nothing said. Keep it in a name of
	its own. Found by reading `obj/vp/class/obj/lisp.vp`, the VP the
	function was made into, beside the last good one.

*	A change to a core native is built and tried in a clone of the tree,
	and a boot image that will not start is mended on the emulator, `echo
	"make all boot" | ./run_tui.sh -e -n 4 -f`, which remakes this
	machine's native code alone: the emulator's `(cpu)` and `(abi)` are
	the host's.

*	An entry or exit change is proved by the binary: build the old and new
	trees each with `make all platforms boot` and `diff -rq` every
	`obj/<cpu>`; only `sys/boot_id`, a hash of the VP source, may differ.

## Push, Pop And Alloc

Pushes and allocs lie end to end, whole words, nothing before, after or
between, as `docs/vm/vp_vm.md` says under Push, Pop.

*	A push lays its registers as if pushed in turn, a word each: after
	`(vp-push :r0 :r1 :r2)`, `:r2` is at `(:rsp 0)`.

*	So anything may be taken back in any grouping: two pushes by one pop,
	a push by a free, an alloc by a pop, nested scopes by one free. Words
	put there may be read and written by offset.

*	What must hold: never take back more than was put on, leave the stack
	as found, allocs whole words. `trace` checks the first and last along
	each path, and `lint` prints them.

*	A value kept across a call goes, best first: in a register the call
	does not trash, a copy each way; fetched again after it, as the lisp
	object of a binding is by `(lisp-this r)`, `class/lisp/class.inc`,
	from the TCB, three loads; and only last a push and pop (Chris: no
	frame where a register will do). Which registers a call leaves are
	what `lint` calculates of it, not a header written wide, which hides
	them. A double over a call that trashes the doubles, as an alloc does,
	goes as its bits in a general register, `vp-cpy-dr` and back, as
	`:double :create` carries its value over its alloc. A push is right to
	keep a function to the trashes its callers rely on, off the hot path:
	`:sys_mem :free` keeps the doubles over the host's `pii_munmap`. Keep it only
	on the paths that make the call: a path that returns with the register
	still holding it exits with it as it is. Read `obj/vp/` of the file
	for copies a value takes on its way to the exit: a `:create`'s answer
	goes straight to the return register, `(call ... `(,argl))`, not by
	one of the function's own.

## `sys/math` And Its Contract

`sys/math` holds the unboxed functions of a number, `q_` fixed, `d_`
double, `f_` single, a value in a register in and a value out. The
classes of numbers and the shader compiler call them directly.

*	Every one of them trashes no more than `:r0` to `:r2` and `:d0` to
	`:d3` (`:f0` to `:f3` the same registers), `+sys_math_trashes` in
	`sys/math/trashes.inc`, which the shader compiler spills by and `lint`
	checks. `i_rand`, `q_intersect` and `q_dist_sqd` are outside it,
	`+sys_math_free`, the sums of points and lines the path code calls.

*	So a caller keeps what it wants in `:r3` up and `:d4` up across them,
	and a new one fits the set, saving what else it uses itself. This is
	that family's rule, not the tree's: other VP reads each callee's
	`;trashes`.

## Loops Over Things That Are Let Go Of

*	Not `(loop-while)`: `(vpif '(a /= b)) (loop-start) ...
	(loop-until '(a = b)) (endif)`. A test at the top of every turn is
	hard on branch predictors.

*	Hold the place in registers above `:r2`, a deref leaves them. Do not
	store it to the stack before the call and read it back after: that
	shape inside a called function cost 5 ns a call on the M4, and not on
	x64 or the Pi. If the function may not trash those registers, push
	them once at entry and pop at exit.

*	`(class/obj/deref-live obj tmp 'label)` lets go of a thing that lives
	on in line, no call, and goes to the label for the last reference,
	where the code calls `:obj :deref` and jumps back. `:list :clear` and
	the iterators do.

*	Never put code after a function's `(signature ...)`. It is a table of
	shorts and what follows can be two bytes off: fine on x64, a fault on
	arm64. A side path goes before the error labels.

*	**A side path frees what it made.** A side path moved in front of the
	error labels frees the frame itself if it returns, and the error code
	that follows frees it before its jump. A callback run on the host's
	stack, `:sys_task :callback`, is written in plain VP with the `slot`
	structure of its caller, as the natives of `service/audio/lisp.vp` and
	`:lisp_target` in `gui/canvas/lisp.vp` are:

		(vp-label 'callback)
			;inputs
			;:r0 = user data (ptr)

			(entry :sys_task :task_callback '(:r0))
			(vp-push :r0)
			(host-gui-call :host_gui :video_close '((:r0 slot_handle)))
			(vp-pop :r1)
			(vp-ret)

		(vp-label 'error)
			(jump :lisp :repl_error ...)
			(signature ...)

		(def-func-end)

## The Shape Of Structured Code

The forms are `lib/asm/code.inc`, each with an optional loop name symbol
last.

*	`vpif`, `elseif`, `loop-while`: all of several conditions hold.
	`vpifnot`, `elseifnot`, `loop-whilenot`: none holds. `breakif`,
	`continueif`: any holds; `breakifnot`, `continueifnot`: any fails.
	`loop-until`: ends when all hold. `gotoif` and `gotoifnot` take one.

*	Of reals, `:d` or `:f` registers, a test that fails is not the opposite
	test holding: a NaN is neither `<` nor `>=`. So `gotoifnot` of reals,
	and every form above that goes by it, is the test's own branch past a
	jump to its label, one more instruction, and a NaN goes as a test that
	fails, as a GPU has it. Of whole numbers it is the opposite branch, as
	it always was.

*	Data in a function, a `(vp-cstr)` string, goes after all its code, at its
	end before `(def-func-end)`. In the middle, a string of a length that is
	not a whole number of instructions leaves the code after it out of line:
	arm64 then runs the tail of the string as an instruction, a SIGILL at
	boot, where x86 and the emulator, which do not care, run it fine.

*	A `vpif` is a switch of its own: a `break` or `breakif` inside one
	inside a loop goes to the end of the `vpif`, a `continue` to a start
	the `vpif` has not got. Name the loop, `(loop-start 'name)`, and
	`(break 'name)`, `(breakif c 'name)`, `(continue 'name)`.

*	A loop guarded by a `vpif` sits one level inside the `vpif`. A `vpif`
	whose body is only a jump is a `gotoif`. A guard whose fall through
	lands on a jump or its label is a `gotoifnot`, never a jump to a jump.
	Never nest two `vpif`s with no `else` between them.

*	A loop that stops on either of two things is `(breakif a)` then
	`(loop-until b)` at its foot. `breakif` with `(loop-end)` costs a jump
	more each time round.

*	Negate a register by `(vp-mul-cr -1 r)`; the emitter makes it a
	negate.

*	A missing or extra bracket shows as an odd error at the end of a form,
	`symbol_not_bound *switch*` when an `(endif)` falls to top level: run
	`brackets <file>` first.

## A Slot Is Memory, And No Passes

No pass keeps the slots of a frame in registers: what is written is what
is assembled, and `lib/asm/vpopt.inc` is the only optimiser. A value
wanted more than once between calls is loaded once to a register and used
from there, not read from its slot again. What an `(entry)` gives in a
register is used from the register, and saved to its slot only if it is
wanted after a call.

*	What `lib/asm/vpopt.inc` takes for granted of memory: two accesses off
	the one register meet if their bytes do, of any width; one by a
	register for an offset meets anything; two registers may point to the
	same place; but a slot, off `:rsp`, and what another register points
	to are taken as apart. So a slot stored to through its address, `(&
	:rsp slot_x)`, and then read by its name with no label or call between
	may give what it held before: read it by the same pointer.

*	`assign` does one thing beyond emitting, a topology sort against
	hazards, `:fN` and `:dN` being the one register. It does not put loads and stores in memory order;
	`load-fields` and `save-fields` do, before it. Add no analysis or
	reordering to `assign`, `call`, `entry`, `exit` or a function's end:
	better code is a change to the `.vp` source.

*	Order the source by hand where it gains: reads and writes forward
	through memory, neighbours together so the arm64 prepass (`pp_pair`
	in `lib/trans/arm64.vp`) pairs them, and the slots of a frame laid in
	the order a call or entry takes them. Not for order alone: count the
	pairs before and after, and add no lines that gain none.

*	A change to VP source not yet known to be right, a script's above all,
	is built in a clone (`git clone`, copy `obj/` in), never the live tree:
	`make` writes what it compiles to `obj/`, and wrong natives there stop
	every session. Only sources whose VP comes out the same, or was read
	and understood, come back.

## Every Load And Store Naturally Aligned

The VP's rule, the user's, 2026-11-22 and again 2026-11-23: a load or a
store of 2, 4 or 8 bytes is at an address of 2, 4 or 8. Of a file's, a
packet's or a caller's bytes at any place, it is bytes one at a time, or
a copy to the stack first (`sys/crypto/aead_open`), or bytes up to a
place of 8 and then 8 at a time (`gui/canvas/fpoly`). A table of the code
of a function is put on its place by `(vp-align +int_size)` before its
label.

*	Why, as the CPUs are: x86-64 never faults; arm64 does not for an
	ordinary load or store of user code, only for its atomics. A RISC-V
	core may fault, the ISA lets it, and on Linux firmware or the kernel
	then does it in software, hundreds of times slower; a LoongArch core
	without it in hardware raises an address error, that the kernel
	does the same for. A misaligned atomic fails on all of them. So
	broken, it is slow on real RISC-V, not wrong, and on the M4 and the
	x64 nothing shows.

*	Code is placed too. No translator moves an instruction that comes
	after data, a table or the strings of a function: it is where the
	data's bytes leave it, and off a place of 4 an arm64, RISC-V or
	LoongArch instruction faults as it runs, a VP64 one off 2 breaks the
	rule. Put the data after the function's last instruction, or `(vp-align
	+int_size)` before the code. `lib/text/xml_parse` had its error path after 43
	bytes of strings: a wrong argument took an M4 node down, `Illegal
	instruction`, and every VP64 node that translated it said `VP64
	UNALIGNED lib/trans/vp64 +858`, 2026-11-23.
	`tests/system/code_place.lisp` looks at every function of
	`obj/vp/` for it.

*	Nothing of ours shows a misaligned load or store but `./run_tui.sh
	-V`, the VP64 emulator validating: QEMU's user mode, as the RISC-V and
	LoongArch suites run, does one without a word, and so does the
	emulator without `-V`. A misplaced instruction QEMU does catch. Prove a change both ways, the dev-cycle skill's point
	6: the code as it was says `VP64 UNALIGNED` with the place, as it is
	says nothing.

## Calls Through A Pointer

A function held in a field and called through it, as a canvas's span,
`+canvas_span`, is called with `(r-call class method inputs outputs reg)`
naming a method whose inputs and outputs it keeps, or `r-jump`. The
caller loads all it wants again after the call but `:r0`, so what is put
there may trash the rest. `trace -l`, and `lint`, can only follow the
method named; `+pointer_families` in `cmd/trace.lisp` says what else may
be there, and it takes the union, as of a virtual method's overrides. A
new span is a line there, or the lint says its callers' trashes are less
than they are. The documented trashes of the callers are that union.
A span that calls on through the field it saved, as `:span_clip` calls
`clip_span`, is in its own family; the lint counts what it loads back
from its frame after the call as kept, so a path that skips the call
must leave those registers as they came (test, then clamp `:r7` and
`:r9`). One span that grows a nums, `:span_capture`, puts `:d0`-`:d15`
in the union, so `:span` and `:fbox` trash them.

## A Walk Back Along The Classes

A virtual call is the dispatch on what an object is, when what differs is
a method of its class: `(call :seq :get_raw ...)` and `(call :array
:push_raw ...)` ask nothing first. Where no virtual call does it, a
binding that takes one of a few kinds and does a different thing for each,
do not ask `:inst_of` of each kind in turn, a call and a walk of the whole
chain each. Walk back along the classes once, by hand, and test each for
the kinds wanted as it is passed: a vtable's first field is the vtable of
the class it is built on, at the offset an object keeps its own, so the
one load steps from the object to its class and on. The first kind met is
the dispatch, and the end of the chain with none met is the error: the
check and the dispatch are the one walk. A binding checks its arguments in
every build, there is no build without the checks, so the check is always
on its hot path, and making it the dispatch is paid back on every call.

	(f-bind :num :vtable :r2)
	(f-bind :seq :vtable :r3)
	(f-bind :list :vtable :r4)
	(vp-cpy-rr :r0 :r1)
	(loop-start)
		(assign '((:r1 +obj_vtable)) '(:r1))
		(breakif '(:r1 = :r2))
		(gotoif '(:r1 = :r3) 'raw)
		(gotoif '(:r1 = :r4) 'error)
		(gotoif '(:r1 = 0) 'error)
	(loop-end)
	;a number

*	The kind met most is tested first, so it costs a load and a compare: a
	list in `(push)`, `class/array/lisp.vp`, is known by the first compare
	and asked no more.

*	A kind that is to be refused but is built on one that is taken, a list
	under `:seq`, is tested before it: the walk meets it first.

*	The vtables are loaded by `f-bind` before the walk, those of the most
	basic classes wanted, not of every class under them.

*	`:lisp :env_args_sig`, `class/lisp/env_args.vp`, is the same walk for a
	signature.

*	Where the kinds are a ladder of exact classes, each built on the one
	before, and nothing else is built on them, the numbers, `:num ->
	:fixed -> :double -> :float`, walk the ladder, not the object: the
	object's vtable loaded once, one `f-bind`, of the class at the bottom,
	and a case a rung, each stepping the ladder's vtable to its parent and
	comparing, past the top the error. `(n2i)` and its kind,
	`class/num/lisp.vp`:

		(assign `((,args +obj_vtable)) `(,vt1))
		(f-bind :float :vtable vt2)
		(switch)
		(vpcase `(,vt1 = ,vt2))
			...a float
			(goto 'new_num)
		(default)
			(assign `((,vt2 +obj_vtable)) `(,vt2))
			(nextcaseif `(,vt1 /= ,vt2))
			...a double
		...
		(default)
			(assign `((,vt2 +obj_vtable)) `(,vt2))
			(gotoif `(,vt1 /= ,vt2) 'error)
			...a num
		(endswitch)

	Each case falling into its own work and jumping over it to the next
	rung, or the walk a run of compares each jumping to its work, measure
	the same: the branches are lost in the call and the `:create`.

*	A `switch` is C's: a case falls through into the next, `(vpcase)` or
	`(default)`, unless it ends in a `(break)`, a `goto`, or an exit and
	`vp-ret` of its own; `(else)` is a `(break)` and a `(default)`.

## Boot Image Functions Run From The Image

The loader, the statics, the kernel and all they call are in the boot
image, `lib/asm/boot_image.inc`, and a node runs those from it, not from their
files. A change to one is not tested till `make` and `make all boot` have
made the image again: a test of it before that tests the old code. The
library natives an image holds are the same, `lib/streams/lisp.vp`,
`lib/image/lisp.vp` and the like: `(ffi ...)` takes the image's copy, so an
edited one is tested only after `make all boot`; a new one runs from its
file at once.

## A New Static Goes Last

A field added to `sys/statics/class.inc` goes at its end, after
`sys_load_trust`, never among the others: code kept from before, the
translator's, knows each field where it was, and a field put in the middle
moves every one after it under that code. Four longs put after
`sys_task_then` booted, five a bus error, then a hang: what crashes is far
from what moved.

And the statics grown at all want a new `snapshot.zip` with the images
made again, `make all boot platforms`: an old image's loader maps the
statics at their old size, and a function of the new build it loads from
its file writes the new fields past that end. The M4's pages are 16 KB
and the end has room to spare, so it builds and runs there; the x64 and
the Pi, 4 KB pages, segfault in the first `make` of a gate. Given the new
image they build and run (2026-12-14, the share of the node).

## The Kernel's Loop Keeps The Time In `:r0`

After `(call :sys_task :timer)` the kernel's loop has the time now in
`:r0`, and the idle sleep is worked out from it. Code put between the two
that uses `:r0` sleeps the node for nonsense: a node that boots, prints its
prompt and runs nothing.

## A New Native And Its `ffi`

*	**Build, then bind.** A new native bound by `(ffi ...)` in
	`class/lisp/root.inc`, or in anything a node reads as it boots: add the
	function and its declarations, build and boot, and only then add the
	`ffi` line and build again. An `ffi` of a function with no native yet
	throws at boot, every node stops, the builder too. If a build is stuck
	on one, take the line out, let the node's timeout end it, build, put it
	back. A native of `lib/` that a file every task reads uses, as
	`lib/text/regexp.inc` uses `regexp-search` and `root.inc` imports it,
	is never bound as that file is read: an install from the snapshot
	starts nodes that read it before the native is made, and every one
	stops, `(ffi path [sym flags]) wrong_types`. It is looked up when it is
	first wanted, `(ffi "lib/text/regexp_search")` as a pattern compiles,
	and kept (2026-12-11, the x64 and the Pi stuck in `make install`).

*	**A new host function** goes last in `host_os_funcs` of each
	`src/host/pii_*.cpp`, its place its index, and last of the `:virtual`
	methods of `:host_os` in `sys/pii/class.inc`, with its
	`(gen-host-call)` in `sys/pii/class.vp`: the emulator calls it by its
	count of arguments and needs nothing more. A host built before it has
	no such entry, so the host says how new it is, the fourth word of
	`(pii-host)`, raised by one: 2 `pii_kill`, 3 `pii_tick`, 4
	`pii_rename`, 5 `pii_fsync`, 6 `pii_post` and `pii_events`. Its Lisp
	is a function of `sys/lisp.inc` that asks `(host-new? n)` and looks
	its native up as it is called, `((ffi "sys/pii/lisp_rename") ...)`, as
	`(pii-kill)`, `(pii-rename)`, `(pii-fsync)` and `(pii-post)` are, not an
	`ffi` line of `root.inc`, so an older host gives `:nil` and an image of
	before still starts. The kernel keeps how new the host is,
	`statics_sys_task_tick`, 0 below 3, and takes the posts only of a 6.
	A host's thread that has something to say posts to the ring of
	`src/host/events.h`, `pii_post`, which the GPU's file sees through
	`pii.h`; it never calls into the VP. Then `make` in
	the shell, `make -f Makefile.mingw`, `make all platforms boot` in one
	session, `make docs` (and put back what it remakes of other work),
	`make snapshot`, 2026-12-10.

*	**A method is a function, named.** A class's `dec-method` names any
	function, its own or another class's: `class/obj/null` for an abstract
	slot, `class/obj/eql` for identity, `class/ints/slice` for `:floats`,
	which comes of `:doubles`. Shared so, a function's calls must dispatch
	through the object; one that names a class's vtable itself is that
	class's alone. The arrays' storage is made by width from the generators
	of `class/array/class.inc`, `(array-slice :ints 4)` in a `def-method`;
	the width is known there and nowhere else.

*	**Raw data is asked for, not known.** `(call :seq :get_raw ...)` gives
	where a sequence's bytes are, how many elements and how wide, a width
	of 0 for a list, which has none; `(call :array :push_raw ...)` puts
	raw bytes on the end of an array in whole elements of its own. `(push)`,
	`(obj-set)` and `(buf-set)` are these, so what takes a str takes any
	array of numbers or raw array. A copy forward is `:sys_mem :copy`,
	the generators' `(array-copy w ...)`, the loop itself at 8 bytes; one
	that takes the elements last first is `:array :copy_raw`, the one
	place that is done. A class's own virtual called from its own
	generated code is `d-call`, not through the vtable: `trace` takes a
	virtual call to trash what any override does.

*	**A signature's case is a class's reach.** In `(signature '(...))`
	a type in capitals, `:NUMS`, is that class exactly; in lower case,
	`:stream`, that class or any built on it. A binding may also test a
	class exactly in its code, `(f-path :nums :vtable)` against an
	argument's vtable: when a class an argument may be changes, look for
	both. `:inst_of` is the test of any built on it.

*	**Errors are checked in the binding, never in the method:** the policy
	of `docs/ai_digest/exceptions.md`, read before guarding anything. The
	inner core checks nothing; the `lisp_*` function an `ffi` names checks
	what Lisp gave it, a type, a size, a path of whole points, and raises
	the error by `:lisp :repl_error`. A crash found from Lisp is mended in
	the binding, never by a test in the method.

*	**Nothing is taken off an argument before it is checked.** Not its
	vtable, not a method of it, not an element of an args list that may
	be empty: `array-bind-args` reads where element 0 would be whatever
	the length. Bindings alike are each made whole by a generator, not
	sent through a shared routine with a method in a register: `(nums-lisp-op
	cls op srcs usage)`, `class/nums/lisp_op.inc`, makes the eleven vector
	op bindings, each checking its args against its own class and only
	then `v-call`ing its op through the first. `fixeds-frac` once bound
	`:fixeds :frac` off its first argument and let a shared checker test
	for a `nums`, and a `nums` has no such method.

*	**A class.inc includes what its own macros and generators call.**
	`includes` holds that what an inline of a `class.inc` needs, that
	`class.inc` includes for itself. A generator that calls another
	class's methods, as `nums-lisp-op` calls `:lisp`'s, goes in a file of
	its own, `class/nums/lisp_op.inc`, included by the `lisp.vp` files
	that use it and include that class's `class.inc`; in `class.inc` it
	would have `class/nums/class.inc` include `class/lisp/class.inc`, and
	every file under `nums` with it. `make it` fails on either fault.
	A count or size from Lisp is refused below nought before anything is
	made of it: `:str :create_from_buffer` takes it unsigned. And above
	what its field holds: a str's length and an array's length and
	capacity are 32 bits, `(dec (<< 1 32))` the most.

*	**`:sys_mem :alloc` never returns 0.** A block up to the last heap's
	cell, `(last +mem_heap_cell_sizes)` of `sys/mem/struct.inc`, 12 KB, is
	a cell of a heap; a larger one is a mapping of its own from the host,
	a heap record at its start, given back by `:free`. One the host will
	not give stops the task, `Malloc fail`: no caller tests for 0, and none
	is to. The heaps are worked out from three numbers there; change those,
	never the list. `:free` trashes `:r0`-`:r2` and no double, it keeps
	them over the host's `pii_munmap`, so a caller may hold doubles over a
	free, though not over a deref, whose deinit may do anything. Nor do
	most inits fail: an init that can says so by declaring `(:r0 :r1)` out,
	0 if it did, and `(gen-create)` tests only those; the rest give `:r0`
	alone, as `:obj :init` does, and nothing tests their creates for 0.

*	**Kept natives are not stamped.** The loader translates a function
	that has no native and keeps the result at `obj/<cpu>/<abi>/<path>`,
	loaded as found by the next node. `make` retranslates when the
	translator sources are newer, but only for the platform it builds.
	After an op or translator change, `make all platforms boot` and `make
	apps`. An emulator crash with no message at the same address every
	time, in one tree and not a clone: suspect what `obj/` holds first.

## Validate Functions Mix

A validate function and a normal one must run together, so `make
validate` with no `boot` gives a system that works.

*	A `(validatecase)` check saves what it uses and changes no structure
	or layout another function reads. If checks need state shared between
	functions, those functions all go in the boot image, as
	`:sys_heap :free` and its guard words do.

*	`(validatecase)` goes round checks, never round a `def-method` or
	`def-func`: no function is made by one mode alone.

*	A validate make writes validate natives over the normal ones. Make one
	in the live tree only for a validate system, with `boot`; try build
	options in a clone.

## VP Ops, The Text Format And The Translators

*	**An op's place never moves.** An op's number is its place in
	`+vp_emit_ops`, `lib/asm/ops.inc`. One make builds the new translators
	with the old, whose dispatch tables are baked in: move an op the
	translators use and they come out garbage. Rename an op in its slot,
	reuse a retired slot, or append before `vp-nop`. A slot may change
	meaning only for ops no translator's code uses: check with
	`grep -ho "^([a-z-]*" obj/vp/lib/trans/*.vp | sort -u`, the ops the
	translators' own code uses. A pure rename builds every object byte
	identical but `sys/boot_id`.

*	**A new op is two stages, on every machine.** The translator a machine
	has kept must know an op before any VP holds it, and the VP of the
	translators themselves is among what it translates. So first the op,
	its emitter, the parser and the translators, with nothing using it:
	`make all boot` twice, `make apps`. Then what uses it, the same again.
	Two commits, the snapshot made again with the second, its translators
	being the ones an install starts with. `(vp-calign)` went in so,
	2026-12-16.

*	**The code alignment is `(vp-calign [fill])`, never a number.** Where a
	function starts, its entry and its end are on `(code-align cpu)`,
	`lib/asm/lisp.inc`, 32 for an x86_64 and `+ptr_size` for the rest, and
	the translator of each CPU makes the op its own. Three places hold
	that figure and must move together or no node boots: `(def-func-end)`,
	the padding of `lib/asm/boot_image.inc`, and the loader's packing,
	`sys/load/class.vp`, which has it in a register by `(vp-add-ar m k
	d)`, `(vp-and-ar m k d)`, `(vp-lea-rar b m k d)`, a constant of m of
	it and k more. `:sys_load :init` finds the function after it in a boot
	image by its own end: the image padded to 32 with the end still on 8
	took an x64's node down in init, 2026-12-16, and an arm64, where both
	are 8, showed nothing. A change to code layout is tried on the x64.

*	**An x86_64 has no branch on a 32 byte boundary.** A jump, a call, a
	return, or a compare and the branch after it, that would cross one or
	end on one is moved past it by no-ops, `lib/trans/x86_64.vp`, since
	an Intel CPU from Skylake on does not keep such a one in its decoded
	cache. It holds because every function starts on 32. So on an x64 a
	function's speed no longer moves with what was built before it.

*	**A function a `.vp` file defines carries its file's prefix.** A build
	worker keeps one file's top level functions for the files it assembles
	after it, and the prebinder puts a function in place of any symbol at
	the head of a form that is bound to one as a `defun` is read. So a
	short name left by one file takes the place of a local of the same
	name, called as a function, in an emitter another file includes
	later: the x86_64 translator's `op2` took `(op2 t to)` of
	`quat-mul-sums`, `class/doubles/class.inc`, `(<< num cnt)
	wrong_types` at `class/doubles/class.vp(844)`, 2026-12-16. Only when
	one worker has both files, so at 3 or 4 nodes, a Pi, in half the runs
	of `make test`, and at 16 never. Every local held the right value;
	`(str quat-mul-sums)` in a `catch` showed the body. The translators'
	are `x64-`, `arm64-`, `rv64-`, `la64-`, `vp64-`, the shared driver's
	`trans-`. And a build is tried at `-n 3` as well as on every core.

*	**VP64's opcodes** are one list, `VP64_OPS` in `src/host/vp64.cpp`, and
	`vp64_ops` in `lib/trans/vp64.vp` follows it: renumber both together,
	with a new host and snapshot, then `make all boot platforms` and `make
	apps`.

*	**The VP text is the format**, what tools `read`, what @Source sends and
	what the loader translates: a raw list of bare op names, `(add-cr 1
	:r0)`, no `progn`, no `emit-`. `lib/trans/vp_parse.vp` parses it as
	bytes, strictly, into the translators' records, no Lisp in the load,
	translate and bind path. Size does not matter.

*	**A build uses the translator it has just built**, so a broken one
	breaks the build at once, and with `boot` the image: recover by `make
	install`. A build that fails to translate one function still ends
	"Done" and keeps that function's old native: grep a make's output for
	"Error", or run `lint`, never judge it by the last line.

## Two Traps In The Lisp Of The Assembler

*	`:nil` is a symbol, and a symbol a sequence: `first` to `last` give
	`:nil` of it, but `(elem-get :nil 0)` is ":" and `(length :nil)` 4;
	`(first :foo)` is ":", true. Test a thing is there before taking a
	part of it.

*	`ascii-code` is a macro, `(num (code %0))` of the form as written:
	`(ascii-code "m")` is 109, but in `(# (gotoif (list r '= (ascii-code
	%0)) 'l))` it is the code of the symbol `%0`, 37 for `%`, every
	compare the same. Of a value, use `(code %0)`. To see what a form
	really emits, read the function's VP in `obj/vp/<path>.vp`.

*	`(# ...)` with no `%0` in it takes no arguments. Given to `each`, `some`
	or `sort` it fails. Use `(lambda (x) ...)`.

