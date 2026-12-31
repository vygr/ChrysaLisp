# Till the Pips Squeak: Squeezing the Lisp Engine

The ChrysaLisp Lisp engine was already fast. [Keeping It Hot](keeping_it_hot.md)
describes why: a function call that lives in the L1 cache, single bucket
environments, a slot hint on every symbol, cells recycled from the top of a
free list.

This document is the story of one working day, the 5th of October 2026, in
which that engine was taken apart instruction by instruction and put back
together. At the end of the day, running the same test suite, it executes 40%
fewer instructions, and the recursive core of the interpreter holds a fraction
of what it did on the stack.

Nothing here is a new algorithm. It is a list of things the engine was doing
that it did not need to do, how each was found, and what it cost. Some of the
things tried did not work, and they are here too.

## 1. The Brief

The brief was short. Squeeze the `:lisp` class till the pips come out. Save
register use, save stack use, strip redundant code, and focus on the hot paths.
Work in from the leaf methods, and let the savings ripple inwards. Everything
must work in both a release and a debug build: there were two then, and
since 2026-10-26 there is the one, `evidence_not_faith.md`. And one priority
above the others:

> We are wanting to crunch the stack use with no speed loss as the priority. So
> any of the recursive core that can save a stack slot has a great effect on
> things.

A Lisp interpreter is a recursion. `:lisp :repl_eval` calls a function, that
evaluates its args with `:lisp :repl_eval`, that calls a function. Every slot
one level of that recursion holds on the stack is paid at every level, in every
task, on every node. A slot saved in the core is saved everywhere.

## 2. Evidence, Not Faith

Before any change, there has to be a number that the change can move. Three
were used, and each step was measured against all three.

*	**The instruction count.** The VP64 emulator runs the release boot image
	one VP instruction at a time, so a copy of it was given a counter for each
	instruction address. Run the test suite under it, add the counts up by
	function, and the result is an exact profile: how many instructions each
	function ran, and how many times it was called. It does not vary from run
	to run. A change that saves 0.3% shows as 0.3%.

*	**CPU time**, of the test suite run serially in one native node. This
	varies by a percent or two between runs, so it confirms a large gain and
	says nothing about a small one.

*	**`make test`**, the build benchmark, which assembles the whole system.
	Self build speed is what a developer feels.

And a gate. Every step had to pass the full test suite on a native build with
1 node and with 10, on the release emulator build, and on a debug build with 1
node and with 10, and leave the lint, `trace -i -l`, with no warnings. The lint
checks that the registers each function says it trashes are the ones it does,
which matters a great deal when the work is moving values out of stack slots
and into registers that have to survive a call.

Later the profiler learned one more trick, a count for every instruction
inside one chosen function. That is what found the last big gain, see section
8.

## 3. Where the Time Went

The first profile, of the test suite, said that the engine was not slow at any
one thing. It was doing a great many small things that added up:

| Function                | Share at the start |
|-------------------------|--------------------|
| `class/lisp/repl_eval`  | 15%                |
| `class/hmap/pfind`      | 10%                |
| `class/obj/deref`       | 8%                 |
| `class/list/clear`      | 6%                 |
| `class/lisp/repl_eval_list` | 5%             |
| `sys/mem/alloc`         | 5%                 |
| `class/lisp/env_bind`   | 5%                 |
| `class/array/slice`     | 5%                 |

Nearly all of that is the cost of *making a call*, not of what the call does.
Slicing the form, evaluating the slice, taking and dropping references, making
a list, making an environment, looking symbols up, and freeing it all again.

## 4. The Call Path, Step by Step

### 4.1 Args evaluated straight into a new list

A call used to slice its form, which copied each arg form and took a reference
to it, then evaluate that list in place, dropping each form's reference as its
value replaced it, and take and drop a reference of the last value on the way
out.

Now it takes an empty list and gives it each value as it is evaluated. The
list takes the value as it is given, with no extra reference.

This one change was 10.7% of all instructions, and `class/array/slice`,
`class/list/ref_all` and `class/lisp/repl_eval_list` fell out of the profile
altogether.

### 4.2 The symbol lookup, in line

A symbol lookup was `:hmap :get`, calling `:hmap :search`, calling `:hmap
:pfind` for the environment and then for each parent, each of those calling
`:hset :bucket`. Four levels of call, to compare a pointer.

The search is now one emitter, `(hmap-search)`, in `class/hmap/class.inc`. It
holds the loop over the parents, the slot test, and the scan, and only calls
`:hset :bucket` for a map of more than one bucket (till section 14 put that
in line as well), which a call environment
never is. `:hmap :get` and `:hmap :search` use it, and so does `:lisp
:repl_eval` itself, so evaluating a symbol makes no call at all.

### 4.3 The prebound function is not evaluated

`:lisp :repl_bind` runs over each form as it is read, and replaces the symbol
in the function position with what it is bound to. So by the time a form is
evaluated, its first element is nearly always a `:func` object, or the lambda
list of a user function.

The engine evaluated that first element anyway, by calling `:lisp :repl_eval`,
to be told that a `:func` object evaluates to itself. For a lambda it was
worse, the lambda list was evaluated as a call of the `lambda` special form,
which went through `:lisp :repl_apply` to a function whose whole job is to
return its argument with a reference.

Now it looks at what the first element is. A `:func` object is used as it
stands. A list that starts with the prebound `lambda` is used as it stands.
Only something else, the rare general case, is evaluated.

And because the form holds its prebound function, the engine does not take a
reference to it, and does not need a stack slot for it. It finds it again from
the form when it wants it.

### 4.4 A special form is a jump

`(if)`, `(cond)`, `(while)`, `(defq)`, `(setq)`, `(quote)` and the rest are
special forms, they are given the form itself, not evaluated args.

They were called through `:lisp :repl_apply`, from a `:lisp :repl_eval` that
had built a 40 byte frame to hold things over the call. But there is nothing to
hold. The value of the special form *is* the value of the eval. So it is now a
register jump, with no frame at all, and the special form returns directly to
whoever called `:lisp :repl_eval`.

### 4.5 A built in function is called directly

A built in function was applied through `:lisp :repl_apply`, which looked at
the function to find out it was a `:func`, and jumped to it. `:lisp
:repl_eval` already knows it is a `:func`, so it calls the code pointer
itself.

### 4.6 The args list is reused

Every call of a built in or a lambda made a list for its arg values, and freed
it after. That is an allocation, an init, a deinit and a free, to hold two or
three pointers for the length of one call.

The Lisp object now keeps a chain of empty lists, `+lisp_args_pool`. `:lisp
:repl_eval` takes one from the chain, and when the call is done, if nobody else
has taken a reference to the list, and it has not grown past its own inline
storage, its values are dropped and it goes back on the chain. The link to the
next is kept in the first element of the empty list, so the chain costs one
pointer in the Lisp object.

Only the first call at each depth of nesting ever creates a list. This was the
biggest single speed gain of the day, 13% of all instructions, and it took
`sys/mem/alloc`, `class/list/create`, `class/list/clear` and `class/obj/deref`
down by half or more each.

### 4.7 The environment is reused

The same idea, for the `:hmap` a lambda call binds its parameters in. The Lisp
object keeps a second chain, `+lisp_env_pool`. `:lisp :env_push` takes an
environment from it, `:lisp :env_pop` puts it back, with its keys and values
dropped. The link is the environment's own parent field.

An environment that was captured, with `(env)`, or resized, is not put back,
it is given a `deref` like any object, and lives as long as its references do.

### 4.8 Binding with no search

The environment of a lambda call is empty when its args are bound. So there is
nothing to search for. For the usual call, a list of plain symbols bound to a
list of as many values, each pair is now written straight into the inline
storage of the environment, and the symbol is told its slot.

That slot does a second job. A symbol given twice in a parameter list, `(lambda
(_ _ x) ...)`, must not be written twice. But the only way a symbol's slot can
point at *itself*, in an environment this loop is filling, is if this loop put
it there. So one compare finds a duplicate, with no scan. That, a `&` symbol, a
list to destructure, or an environment that is not empty, goes to the general
code.

This is an emitter, `(lisp-bind-fresh)`, used by `:lisp :env_bind` and by
`:lisp :repl_eval`.

### 4.9 The values are moved, not copied

`:lisp :repl_eval` owns the args list of a lambda call. Nobody else can have a
reference to it. So when it binds the args it does not give the environment a
reference to each value and then drop the list's reference, it *moves* them.
The list is left empty, and goes straight back on its chain, before the body
of the lambda runs.

## 5. The Stack

### 5.1 `this` is not kept on the stack

By contract, a method of the `:lisp` class is given the Lisp object in `:r0`
and gives it back in `:r0`. Every method in the recursive core kept it in a
stack slot, to be able to do that.

But each `:lisp :repl_eval` gives it back, so across an eval it is simply
still in `:r0`. Across a call that keeps to the low registers, it can wait in
a high one. And when it really has been lost, after a call that trashes every
register, it can be fetched again, the task control block has held it all
along:

```vdu
(defun lisp-this (r)
	(fn-bind 'sys/statics/statics r)
	(assign `((,r statics_sys_task_current_tcb)) `(,r))
	(assign `((,r +tk_node_lisp)) `(,r)))
```

Three loads, on the paths that need them, in place of a slot at every level
of the recursion.

`:lisp :repl_error` takes it from there too. It is cold code, and now nothing
has to keep the Lisp object to hand just in case it has an error to report.
Its first input was removed, from the declaration and from every one of its
350 callers.

### 5.2 Drop a value without a call

`:obj :deref` is a call, and a call trashes registers, which is why so much
was kept on the stack. But most of the time the object being dropped has
another reference, the environment has it, or it is a symbol. So:

```vdu
(class/obj/deref-live value tmp 'last_ref)
```

emits the decrement in line, and only jumps to the label, where the real call
is made, if this is the last reference. The usual case costs no call and loses
no registers.

### 5.3 What each form now holds

All of that, together with the changes to the call path, gives this. The
figures are what one level of the recursion holds on the stack, as well as its
return address, while it calls down to the next.

| Form                            | Before | After |
|---------------------------------|--------|-------|
| a symbol, or a self evaluating form | 40 | no call that recurses |
| a special form                  | 40     | 0, it is a jump |
| a built in, while its args eval | 40     | 16    |
| a built in, while it runs       | 40     | 8     |
| a lambda, while its args eval   | 40, and 8 for `:repl_apply` | 16 |
| a lambda, while its body runs   | 40, and 8 for `:repl_apply` | 0  |
| `(progn)`, a body of one form   | 24     | 0, it is a jump |
| `(progn)`, a body of more       | 24     | 16    |
| `(if)`, over its test           | 24     | 8     |
| `(while)`                       | 16     | 8     |
| `(cond)`                        | 32     | 16    |
| `(catch)`, while its form runs  | 48     | 8     |
| the printer, for each list in a list | 48 | 32    |
| the repl, for each `(import)` in an import | 64 | 48 |

The 16 bytes a call holds while its args evaluate is the form and the args
list. There is no slot for where it has got to in the form, that is worked out
from the length of the args list so far.

Take a recursive function, `(defun f (n) (if (= n 0) 0 (+ 1 (f (- n 1)))))`.
Adding up the frames above, with a return address for each call, each level of
it held about 150 bytes of stack. It now holds 32: the return address of the
call of `f`, and the 16 bytes and return address of the `+` whose arg is the
next call. The `(if)` and the body of `f` hold nothing, they are jumps.

## 6. The Results

The test suite, run serially in one node, on an Apple M4:

| Measure                      | Start of day | End of day |
|------------------------------|--------------|------------|
| Instructions                 | 15.05 G      | 9.01 G, 40.1% fewer |
| CPU time                     | 1.021 s      | 0.63 s     |
| Stack depth of the suite's parked tasks | 3,288 bytes | 1,552 bytes |

The build benchmark, `make test`, mean time for a full build:

| Machine                      | Start of day | End of day |
|------------------------------|--------------|------------|
| Apple M4, 1 node             | 0.543 s      | 0.316 s    |
| Apple M4, 19 nodes           | 0.076 s      | 0.053 s    |
| Apple M4, 16 nodes, what `-n 0` now gives | | 0.050 s  |
| Raspberry Pi 4, 8 nodes      | 2.3 s was the best ever seen | 1.45 s |
| Intel i9-8950HK MacBook, 10 nodes | about 0.23 s | 0.18 s to 0.20 s |

The M4 figures were measured at both ends of the day. The start figures for
the Pi 4 and the Intel MacBook are what had been seen on them before the work,
not runs made that morning, the end figures for both were measured, two runs
each.

How the instruction count fell, step by step:

| Step                                                   | Total, of the start |
|--------------------------------------------------------|---------------------|
| Start                                                  | 100%                |
| Leaf methods, frame only for a call                    | 99.3%               |
| Args evaluated straight into a new list                | 88.7%               |
| Symbol lookup in line                                  | 86.6%               |
| Prebound function seen without a call                  | 85.6%               |
| `:env_bind` fast path                                  | 83.7%               |
| `this` off the stack, `(progn)` and the flow forms     | 82.8%               |
| Special form a jump, built in called direct, lambda in line | 77.0%          |
| Args list reused                                       | 67.2%               |
| Environment reused                                     | 63.2%               |
| Bind with no search                                    | 61.8%               |
| Lookup in line in `:repl_eval`, args moved             | 60.6%               |
| General `:env_bind` in registers                       | 60.4%               |
| Boot environment in buckets                            | 59.9%               |
| The cold methods in registers, section 9               | 59.9%               |

## 7. What Did Not Work

Not every idea paid, and the ones that did not are as much a part of the
method as the ones that did. Each of these was built, measured, and removed.

*	**Looking the function symbol up in line.** The first thought for the
	function position was a fast symbol lookup. It gained nothing, because
	the function position is not a symbol by the time it is evaluated, it is
	prebound. Seeing that led to 4.3, which did pay.

*	**A key mask on each environment.** A 64 bit mask on each call
	environment, a bit for each key, so that a search could pass over an
	environment that could not hold the key with one test. It was right, and
	it cost more than it saved. The search was not spending its time walking
	small environments.

*	**Growing a map when a bucket gets long.** The guess was that the
	environment of a task, 19 buckets, was filling up. It triggered 24 times
	in a full build and changed nothing.

*	**Rewriting the general bind.** The general path of `:lisp :env_bind`
	was rewritten from stack variables to registers on the guess that the
	stack variables were its cost. It is cleaner and a little shorter. It is
	0.2% faster. The guess was wrong.

The last three have one thing in common, they were guesses at where a cost
came from. What ended the guessing is the next section.

## 8. The Scan Nobody Saw

`:hmap :search` was averaging about 200 instructions a call, in a full build.
A search that finds its key at the hinted slot of the first environment is
about 20. So something was scanning, a lot, and three guesses at what had
missed.

So the profiler was made to count every instruction inside that one function.
The answer was in the counts of the scan loop:

*	1.8 million searches in a build.

*	45 million steps of the scan loop.

*	4 thousand of the scans found their key.

*	42 thousand searches ended with the key not found at all.

The boot environment, where every built in function and every function in
`class/lisp/root.inc` lives, is one bucket of 828 symbols. That is deliberate,
a symbol's slot hint finds it there with no hash and no divide.

But the boot environment is the last map of *every* search. And a search for a
symbol that is not bound anywhere has to scan all of it to know. The reader
does exactly that, all the time. When it expands and binds a form, it looks up
the first element of each list, to see if it is a macro or a function. The
first element of a parameter list, `(a b c)`, is `a`. The first element of
`(:r0 :r1)` is a keyword. Neither is bound. Each one was a walk over 828
entries. 42 thousand of them is most of those 45 million steps.

The fix is one line at the end of `class/lisp/root.inc`:

```vdu
(env-resize 509)
```

The boot environment still loads as one bucket, and is then spread over 509,
512 since section 14 made every count a power of two. A symbol that is not
there now costs a look at one short bucket. A full build
runs 4.4% fewer instructions, and `:hmap :search` went from 198 instructions a
call to 86.

## 9. The Rest of the Class, and a Bug in the Optimiser

With the hot path done, the rest of the `:lisp` class was brought to the same
style: `(catch)`, `(ffi)`, the repl, `:lisp :run`, the printer, the reader and
its symbol and string readers, `:lisp :repl_expand`, `:lisp :repl_bind`,
`:lisp :repl_eval_list` and `:lisp :repl_error`. They were written with
script variables, which give a method one stack frame, made on entry, that
holds the Lisp object and every value it uses for the whole of the method.
They now use registers, and stack only what has to live over a call, for as
long as it has to.

Most of this is cold, and was done for one style through the class. It moved
the test suite's instruction count by nothing that shows. But the read,
expand, bind path is what loads every source file, and a full build runs 1.0%
fewer instructions for it, 4.164 G from 4.204 G. And three of these nest, so
their frames are in the table in section 5.3.

Only `:lisp :init` and `:lisp :deinit`, in `class/lisp/class.vp`, are left as
they were. They run once for a task, in a straight line, and script variables
read well there.

### A push moved the stack, and the optimiser did not know

The rewritten string reader crashed the system at boot, on the native build
and on the emulator alike. Reading the source found nothing wrong with it,
because nothing was.

The instrumented emulator was given a handler, to print the VP registers and
the top of the stack when it faults. At the fault `:r0` held `0x22`, a double
quote, where it should have held the string stream, and so did `:r2`. The
code was:

```vdu
(assign `((:rsp ,+ptr_size)) '(:r2))
...
(vp-push :r1)
(call :stream :write_char `((:rsp ,+ptr_size) :r1))
```

The generic VP optimiser, `lib/asm/vpopt.inc`, turns a read of a stack slot
into a register copy, if it finds an earlier read or write of the same offset
from `:rsp` with nothing between that changes it. An alloc or a free ended
that search, they move `:rsp`. A push or a pop did not. So the second read of
`(:rsp 8)` became a copy of `:r2`, the slot that was at 8 before the push.

The gap had been there all along. Code written with script variables only
allocs and frees, so nothing had ever pushed between two reads of a slot.
Push and pop now end the search. It is one more case of section 8, the fault
was not where the crash was, and looking at what the machine had done found
it when reading the source could not.

## 10. What Was Learned

*	**Measure what cannot be argued with.** An exact instruction count turned
	every question into a number. Most of the steps above are worth one or two
	percent, far below what a stopwatch can show, and they add up to 40.

*	**The cost was in making the call.** Not one of these changes makes any
	Lisp function do its work faster. All of them remove work that was done to
	get to the function and back.

*	**Know what is already true.** The form holds the prebound function. The
	environment of a call is empty when it is bound. The engine owns the args
	list. The task control block has the Lisp object. Each of those was already
	a fact, and each removed code once it was used.

*	**Reuse beats allocate, however fast the allocator.** The cell allocator
	is a few instructions. Not calling it at all is fewer, and there is the
	init and the deinit that go with it.

*	**The common case in line, the rare case out of line.** A value nearly
	always has another reference. An environment is nearly always not
	captured. A call is nearly always plain symbols. Each has a short straight
	path, and a label to jump to when it is not so.

*	**A guess is a place to look, not an answer.** Three plausible guesses
	about the search were wrong. One afternoon of counting was right.

## 11. Care Points

These are the things the new engine relies on, that the old one did not.

*	**The form keeps its function alive.** `:lisp :repl_eval` takes no
	reference to a prebound function. It already relied on the form staying
	as it is while its args were evaluated, this leans on the same thing. Code
	that rewrites the first element of a form that is running, in place, would
	break it. A function that has to be evaluated still gets its reference.

*	**The two chains are not bounded.** A task keeps as many empty args lists
	and environments as its deepest nesting ever needed, till its Lisp object
	is freed. Each is one small cell. One that grew past its inline storage
	is freed as before, not kept.

*	**The stack figure is a high water mark.** Every build scans each live
	task's stack for the canary it was filled with, and gives the deepest any
	live task has been: the mark of the tasks alive now, and so it falls as
	they end. A validate build also checks the margin on every function
	entry.

*	**The floor of the task stack is the host.** A host call runs the host's
	C code on the stack of the task that made it. On the Mac, a task stack of
	3,072 bytes runs the test suite and a build, and 2,560 does not start. The
	Lisp engine is no longer the larger part of what a task needs.

## 12. A Second Day: the Rare Path Pays

What follows was done on 2026-10-12 and 13. The times are of the M4, in ns,
the best of several goes, from `bench`, see the end of this section.

### The declaration is of the worst path

A function is declared to trash what it may trash on any path. What calls it
pays for that on every path, in registers it may not keep a value in. Three
times the worst path was rare and the fix was the same: the rare path saves
what it uses, and the declaration becomes that of the common one.

*	**`:obj :destroy`** pushes `:r3` to `:r14` round the `deinit` it calls, and
	an object with no `deinit` of its own is freed at once. A deref trashes
	`:r0` to `:r2`, was all fifteen.

*	**`:array :set_cap`** pushes `:r3` to `:r5` round its realloc. A push to an
	array or list trashes only the registers it gives its answers in.

*	**`:stream :read_char`**, `:write_char`, `:read` and `:write` push what
	the next buffer may trash round that call. To read a char trashes two
	registers, was nine.

`trace -w` wrote several hundred narrower declarations from these. None of
them moved `make test`. They are what the rest stands on.

### The check that a caller does not lean on more than is declared

`relies`, run by `lint`: a register read after a call that is declared to
trash it. Eleven places were double, two of them faults.

### One list of args for a loop

`each!`, `some!`, `map!`, `reduce!` and `filter!` made a list of args, filled
it, applied the function and destroyed it, for every element. They make one
before the loop. After each apply, if its count is 1 nothing else holds it,
and it is emptied and filled again. If what was called kept it, `(list)`
gives it back as its value, it is let go of and the next time round has a
new one.

| A time round, a million elements | Before | After |
|----------------------------------|--------|-------|
| `each!` of `progn`, 1 seq        | 10.1   | 4.1   |
| `each!` of `eql`, 2 seqs         | 13.2   | 6.5   |
| `map!` of `+`, 2 seqs            | 19.5   | 11.5  |
| `reduce!` of `+`                 | 17.0   | 9.0   |
| `map!` of `list`, args kept      | 14.2   | 14.5  |

### A loop that puts its place on the stack round a deref

`:list :clear` stored its place in the list to the stack before each call
to `:obj :deref` and read it back after, from when a deref could trash every
register. Every list destroyed goes through it.

On the M4 that shape, inside a function that is itself called, cost about 5
ns a call. The same instructions in line cost nothing. A call by itself cost
0.3 ns. On the x64 Mac and the Pi there was no such cost. **Why is not
known.** A guess is the prediction of whether a load depends on a store
before it. It would take the processor's counters to say.

**Looked at again the same evening, and the 5 ns was not found.** It came
from builds made to try things, which were not kept, on a test that the
diary of that day says was in part luck. From what was committed:

*	The tree where the iterators call the old `:list :clear`, built again
	in a copy, against the one after it where they empty their args in
	line: 5.1 against 4.1 ns a time round for `each!` of one sequence, 8.1
	against 7.1 for two. One ns, not five.

*	The shape written by hand in arm64 assembly, a program of its own, a
	throwaway that was not kept: called or in line, its place on the stack
	or in registers, 0.6 to 0.8 ns a call. A call is 0.45 of that.

*	In that program, the two loads after the call made one load pair, as
	the arm64 back end makes of two loads side by side, cost 1.2 to 1.3 ns
	a call, double: the pair reads one slot written that time round and one
	written long before. But the old tree built with no loads paired at
	all, anywhere, gave the same 5.1. So that is a thing of the program
	and not of the system as it was.

So what can be shown is a call's worth and no more, and it needs no
counters to say why. The guess above, of a load that waits on a store, is
not held up by anything measured.

`:list :clear` now pushes three registers once and holds its place in them,
and lets go of an element that lives on in line, `(class/obj/deref-live)`,
with no call. Lists of three or more are 10 to 15% quicker to drop. The
iterators empty their args the same way, in line: that measured 0.5 to 3 ns
a time round better than a call to the new clear.

### What did not work

*	**The iterators kept more in registers.** A quarter of their trips to the
	stack went. No time changed: the apply leaves no register, and it is most
	of a time round.

*	**The first way of emptying the args, a call to the old `:list :clear`.**
	It gained 5 ns with some functions and nothing with others, and with
	lists that stay in the cache some were slower than before. The first
	numbers were in part the luck of the test. A matrix of iterator against
	function, at two sizes of list, is what showed it.

*	**`(loop-while)` put down as a test, the body, and the test again.** It
	was right, and it changed 373 objects. On the x64 Mac most things were 1
	to 6% quicker. On the M4 nothing was, and `(+ 1 2)` was 11% slower. Not
	kept. Where a loop is hot it is written by hand as a `(loop-start)` and
	`(loop-until)` in a `(vpif)`.

*	**Code put after a function's `(signature)`.** It is a table of shorts, so
	what follows can be two bytes off. The x64 does not mind. Both arm64
	machines stop at the first instruction of it.

*	**A pass that kept the slots of a frame in registers,
	`lib/asm/slots.inc`.** It saw a function whole, once it was assembled,
	and gave each slot it could follow a register of its own. Of 1,074
	functions it changed 42: 217 stack loads and 74 stores went, 375
	register copies came, 85 more instructions and 528 more bytes of arm64
	than the source as written gives. It was a sixth of every build, `make
	test` on one node 0.286 s with it and 0.238 s without. Taken out. What
	it looked for is done in the source: a value wanted again between
	calls is held in a register the function already has, and no copy is
	added to get it there. 31 of the 42 were written so by hand, and are
	1,770 instructions with 155 stack loads and 108 stores, where the pass
	had them at 2,020, 198 and 181. How: look up what each call is
	declared to trash and hold what lives over it in a register it
	leaves; use what a call gives back, a stream its stream, an insert
	its map, in place of a reload; make the frame only round the call
	that keeps nothing; and give the usual path, a symbol found, a
	texture cached, no frame at all. Two it had made worse,
	`repl_eval_list` and `repl_progn`: a copy on the hot path to save a
	load on the rare one.

*	**A sort in `(assign)` that put loads and stores in the order of the
	memory.** Neighbours of one base are what the arm64 prepass makes LDP
	and STP of. Run alternately with and without, one node: 0.290 to
	0.293 s without, 0.300 to 0.305 s with, 3 to 4% of every build, for 43
	more pairs and 200 bytes less. Not kept. `(assign)` sorts for hazards
	only; `(load-fields)` and `(save-fields)` impose the order where the
	source asks. A build of the sorting assembler, kept apart, said where
	the source was out of order, and the source was changed: 54 assigns
	reordered, three frames laid in the order their calls load them, and
	`(load-fields)` in the PCB router and the curve generators, with the
	registers of `(vec-push)` where `(vec-load)` took a list in its own
	order. 39 more pairs, no line added to the assembler.

*	**Forward order for its own sake.** 19 calls that load their slots out
	of the order of the memory, given registers loaded in order by a
	`(load-fields)` before them: the same count of instructions, no more
	pairs, 19 more lines. Not kept. An order is worth a line where it
	makes a pair or saves a copy, and the count of pairs says which.

*	**Two assigns made one where the second reads what the first wrote.**
	The sort that keeps a reader ahead of a writer turns them round, and
	the code is wrong. Of 744 assigns that stood next to another 544 are
	so and stay apart; 184 were made one with their neighbour, the VP the
	same to the instruction. And a build of code that is wrong is written
	to `obj/`, where the next session loads it: what is not yet known to
	be right is built in a clone of the tree.

### A clock that is cheap to ask

`(task-slice)` asks if its slice of time is up, every time it is called, and
asked the host the time of day to know. Chris: "the expense of testing the
host's time value each call. Just how expensive is asking the hosts what time
it is ?" Measured in C: `gettimeofday` is 9 ns on the M4, 20 on the x64 Mac
and 51 on the Pi 4, and that was most of what a `(task-slice)` cost over the
call of it.

The host has a second clock, `:host_os :pii_tick`, a count of usec that never
goes back and may step by a part of a ms. On macOS it is
`mach_approximate_time`, the kernel's own note of the time read with no call
into it, 1 ns. On a 64 bit ARM Linux it is the processor's counter, which a
program may read. Elsewhere it is the clock there was. A host says how new it
is, the kernel asks as it starts, and an older host is asked the time of day
as before.

| `(task-slice)`, ns | M4 | x64 Mac | Pi 4 |
|--------------------|----|---------|------|
| Before             | 18.0 | 47.6  | 176  |
| After              | 15.8 | 32.0  | 131  |
| `(eql 1 2)`, a call that asks nothing | 14 | 22 | 107 |

What is left is the call from Lisp, not the clock. A thread of the host that
sets a word of memory when the slice is up was the other way: it would save
a few ns more, and wake a thousand times a second in every node, at work or
not.

### The edges of a scan line, already in order

This one is not the evaluator, it is `:canvas :fpoly`, and it is here
because it is the same lesson. A label in the Storage app was given a line
of 4,000 characters and the desktop stopped for most of a minute.

The fill keeps a list of the edges the scan line cuts, and where the rule is
non zero, or the edges hard, wants them in order across. It sorted them
afresh on every scan line, by taking each from the list and walking the
sorted list from its head to find the place. But they come from the scan
line before, so they are in order already, and each then walks the whole of
what is sorted so far. The sort was at its worst on exactly what it was
always given. With soft edges there are eight scan lines to a pixel.

| A line of text, 14 point, M4 | before    | after   |
|------------------------------|-----------|---------|
| 5 characters                 | 24 µs     | 19 µs   |
| 20                           | 166 µs    | 62 µs   |
| 80                           | 2.5 ms    | 0.26 ms |
| 400                          | 68 ms     | 1.7 ms  |
| 1,000                        | 1.5 s     | 9.7 ms  |
| 4,000                        | 43.5 s    | 80 ms   |

It took three goes, each found by measuring what the one before left.

*	The edges of before are put into a list that goes down, where one that
	is no less than the head goes in at the head, and that list is turned
	round. What it costs is the edges that crossed. 1,000 characters, 1.5 s
	to 48 ms. Not yet a straight line: a row of 4,000 boxes left to right
	was, right to left was not.

*	The edges that begin on a scan line had been put at the head of the
	list, to be sorted with the rest, and every edge of before that was to
	the left of one walked past it. They are sorted among themselves, and
	merged in with one pass. 1,000 characters, 9.6 ms; 4,000, 270 ms, still
	more than its share.

*	Leaving out each part in turn, in a build that drew wrongly, said it was
	the sorting of the new edges among themselves. They come nearly in
	order, glyph by glyph, with the edges of one glyph in any order, and a
	walk from the head was long for one of the two ways round. Each is now
	looked for from where the one before it went in, if it is no less than
	that. 4,000 characters, 80 ms, and paths in the other order no worse.

What I guessed and was wrong about on the way: that the array of edges was
copied as it grew for each path (it doubles), and which way round the edges
of a line of text arrive.

What held it to be the same picture: text, a star that crosses itself, 300
boxes that overlap and 120 lines that cross, each with hard and soft edges
and both rules, the paths in three orders, hashed with the fill of before
and after. All the same. The orders are now a test,
`tests/gui/canvas/fpoly.lisp`, with a line of 2,000 characters that it
fills; its time is a bench, `tests/bench/bench_fill.lisp`.

A filled disc, which has two edges to a scan line, is as it was, 100 µs.
The fill is in the benchmarks now, `tests/bench/bench_fill.lisp`, with
`bench_str`, `bench_map` and `bench_stream` beside it.

And a `Text` draws only the first 512 bytes of its line, cut between
characters, `(text-most)`: Chris, "I don't think it would harm to limit the
size of any text that can be asked to be texture cached." A line is one
texture, and one wider than any screen is no use.

### Benchmarks

`bench` runs the modules in `tests/bench/`, each a file of `(bench name per
body)` forms, and prints what each took. `bench -s file` keeps the times,
and `bench -c file` shows each beside what was kept and how far it moved. They
are not tests and `tests` does not run them.

*	Run them on a quiet machine. A time of a few ns moves by a few percent
	from one run to the next with nothing changed, and on the M4 some move by
	more, both ways.

*	One size of data is not enough. `bench_iter` is lists too big for the
	cache and `bench_iter_small` is the same loops on lists that stay in it.
	A change that helped one and hurt the other was found only by having
	both.

## 13. The Build: Caches All the Way Down

In November 2026 `make` was taken apart and put together as what it is, a
chain of things made from other things: a file, its VP, each platform's
code of it, each platform's boot image. Each is kept with a key of what it
was made from, and made again only when that is not what there is. The
docs are [VP translation](vp_translation.md) and
[Evidence, not faith](evidence_not_faith.md). What follows is what the
measuring taught, the wrong turns with it. M4 Max, 20 nodes, least of 5,
ms, at the start and the end:

| Build | Before | After |
|---|---|---|
| `make`, nothing to do | 15.3 | 3.3 |
| `make platforms boot`, nothing to do | 203.8 | 6.1 |
| `make all platforms` | 157.6 | 57.2 |
| `make all platforms boot` | 341.7 | 77.4 |
| `make`, one function changed | 21.9 | 14.1 |
| `make platforms boot`, one function changed | 254.2 | 37.0 |
| `make test`, mean | 37.7 | 38.8 |

What did it, biggest first:

*	**One farm.** Each platform had a herd of workers of its own, one after
	another, and each read every bundle again. Now a job is a file,
	assembled once and its code made for every platform that wants it, and
	the boot images are jobs of the same herd, made at once when the code
	is in. `make all platforms boot` 148 to 82.

*	**What is the same is not made.** Keys of content, not ages: a file
	touched makes nothing, a comment makes the file's VP and no code, an
	image that is of its code is left. The work a make had done every time
	to find there was nothing to do went the same way: the facts of the
	tree once a make and not once a platform, the walk of the tree kept by
	the ages of its folders, the functions the tree makes kept from one
	image to the next.

*	**The make's own task is one core.** What it did one at a time while a
	herd stood idle was moved to the herd, or not done: the scan workers
	hash the files they read, the images are made by workers.

*	**A worker gives way.** A worker ran a file's functions, and a boot
	image's thousand, with no task switch: nothing else on its node ran
	till the job ended, not the links that carry other nodes' mail through
	it, nor the make if it was there. It gives way after each function
	now, `(task-slice)`, a read of the clock till its millisecond is up.
	The longest any task of 19 nodes waited for its turn during a build
	was 19 ms and is 10 to 13. A build on a full mesh, every route direct,
	is no faster for it. One whose mail goes through working nodes is:
	`make all platforms` on 16 nodes 69 ms to 63 on a mesh, 74 to 70 on a
	tree, 79 to 74 on a ring.

*	**More workers than nodes, where the nodes are few.** A herd of one
	worker a node did not put one on each. A child is asked of a node and
	stays if no neighbour has fewer tasks, and the make's own task, the
	terminal, a service, each count one: on 4 nodes 3 had workers,
	sometimes 2, and an emulated install on a Pi 4 took 28.5 s or 37.5 by
	which. And a worker whose answer is on its way to the make, its next
	job on the way back, is idle: a quarter of its time on 16 nodes, more
	on any shape but the full mesh, 39% on a ring. The herd is now one
	worker and three more for each node beyond the first, to no more than
	20, or one a node where there are more nodes than that: 10 on a Pi 4's
	4 nodes, 20 on 8 nodes or on an M4's 19. The spare ones fill the nodes
	that were left, and one works while another waits. `make test` on the
	M4, before and after: 2 nodes 221 ms and 158, 4 nodes 119 and 89, 8
	nodes 70 and 55, 12 nodes 51 and 43, 19 nodes 37 and 37.

### What did not work

*	**Placing the herd by other means.** Each worker pinned to its node,
	and a node's count of tasks made honest, a task that waits for mail
	taken off it by the kernel: both put a worker on every node with no
	more workers than nodes, and both were slower than the spare workers,
	`make test` on 4 nodes 105 ms against 89, a worker still idle while it
	waits to be fed. The count as it is also steers work away from a node
	with a desktop or a service on it, and an honest one would not. The
	make stepping its own count down while it only gives out work, as a
	pipe does, was no better than not. And a herd of twice the nodes is
	right for 4 and wrong for 19, 44 ms against 37: a worker more there
	is only its set up.

*	**Fewer workers than nodes on a big machine.** On 19 nodes a herd held
	to 16 was the same, to 12 slower, 46 ms against 37: one a node is fed
	all the way up.

*	**Another shape of network.** A full mesh is best or equal at 16 nodes
	and at 8: `make test` 41 ms, a star 46, a mesh 50, a tree 55, a ring 65.
	Each hop is a link that polls.

*	**Reading a function's code before writing it**, to write only what
	changed. Two thirds of a forced build of every platform is the saving
	of 6,400 small files, 124 ms of 180 on one node. A read first halves
	that on one node and is worse on 19, 92 ms against 56: reads from many
	processes at once wait on each other more than writes do.

*	**A job for each platform of a file**, in place of one for all of them.
	It spreads the work finer and it was slower, `make all platforms` 76
	against 57: six times the mail and six reads of a bundle cost more than
	the spread saved.

*	**Code made only of the functions of a file that changed.** The worker
	kept the bundle that was there and made code only where a function's
	text was not in it. The first go looked each text up in the old bundle
	as a substring, and was slower by 5 ms on one platform and 29 on six:
	the search cost more than translating the 25 functions it saved. The
	second took the old bundle apart once and compared strings. It gained
	3.8 ms on the M4 for six platforms, 3.9 on the i9, nothing on a Pi 4,
	and nothing anywhere for one platform. The code of a file is soon
	made: 26 functions in half a millisecond. It was not kept, it added
	what has to be understood for nothing that could be felt.

*	**A key that is a hash of a sorted text.** A file's key was the hash of
	the names and hashes, in order, of all it includes. Natively that is 23
	ms for the tree and only when something changed, and no native timing
	showed it. An install makes every key at once under the emulator, and
	there it was 0.4 s of 1.7, with another 0.23 for a small farm run
	first. The install's first step had gone from 1.2 s to 1.9 and was not
	seen for a day, because its second step had halved and only the total
	was looked at. A key is now a fold of a number of each file, with no
	sort, no text and no hash.

### What was learned

*	Time the parts. A make made to say where its time went, a line of
	milliseconds for itself and one for each job of a worker, showed in one
	run what a day of whole timings had not: on a Pi 4 the tree walk was 15
	ms of every make and the list of functions 60 of every boot build, and
	the code for five more platforms, which was thought to be the cost of
	them, was 6.

*	Time it where it is slow. The emulator is fifteen times slower than
	native code and a Pi 4 five times slower than an M4, and each shows what
	the fast machine hides. Every step of an install is timed against the
	day before, not the install as a whole.

*	Compare in one tree, turn about. A copy of the tree in another folder
	read a millisecond slower for the same code, and the M4 drifts by a
	millisecond over an afternoon: two variants are timed in the same tree,
	one then the other, and again.

*	A guess at what will help is a guess. Three of the four above were
	expected to gain.

*	Count before walking. A key walked all a file includes, 93 files on
	average, for each of 151 files. 82 of the 93 are the same for every
	one of them, the assembler. Walked once and each key begun from that,
	it is 1,700 files and not 14,100, and the keys are the same keys. The
	count took a minute to get and was not asked for till a Pi 4 showed
	the walk as seconds of an install.

*	What is noted is only true of what the one who noted it wrote. A build
	by an older make, in the same tree, left bundles, code and an image
	that the notes described as something else, and nothing said so. It
	was found by building an old commit to time it. A cache needs to know
	its files are its own: here by the age of each, noted with it.

## 14. A Third Day: the Scans Counted Again, and a Bucket by a Mask

Section 8 counted the scan loop once and found the boot environment. It was
counted again, over a full build, with a counter for each way the search of
one scope ends:

*	13.5 million lookups, and 20.9 million scopes searched for them, 1.55 a
	lookup.

*	88.1% of the scopes searched gave the key at its slot hint. 0.14% gave
	it by a scan.

*	7.6 million scans, and 99.75% of them found nothing: a name that is not
	of that scope, scanned past on the way up to the scope that holds it.

*	55 million steps of the scan loop.

So a scan is not how a key is found. It is how a scope says no. And the steps
were not spread evenly over the scopes that said it:

| The scope scanned               | Scans  | Steps  | Steps a scan |
|---------------------------------|--------|--------|--------------|
| One bucket, 14 names or fewer   | 6.40 M | 16.4 M | 2.6          |
| One bucket, 15 names or more    | 0.56 M | 35.3 M | 62.7         |
| A bucket of a map of many       | 0.62 M | 3.2 M  | 5.1          |

One scope in 23 held 15 names or more, and those took 64% of the steps. They
are two scopes. One is the boot environment while `class/lisp/root.inc` loads,
once a node as it starts. The other is that of `(def-func)`, the function
being assembled. It holds the names of its registers and its labels, 16 to 84
of them, and every name the function's code uses that is not one of them is
looked for there on its way up.

### The assembler's scope in buckets

One line at the top of `(def-func)`, `lib/asm/func.inc`:

```vdu
(env-resize 7)
```

Counts from 3 to 61 were timed. On the M4 every one of them beat one bucket,
by 1.5 to 3%, and 7 was within 3 milliseconds of the best. On a Pi 4 31 and
61 timed slower than one bucket: the scope is made for every function, and
each bucket is a list to make and to free. So 7. Every file the
build makes, for every platform, is the same byte for byte with it and
without.

### The bucket by a mask

A map of many buckets chose a key's bucket by the remainder of its hash by
the number of buckets, a divide, in `:hset :bucket`, which `(hmap-search)`
calls, and in `:sym :intern_pstr`, which every symbol the reader reads goes
through.

The count is now made up to a power of two where the buckets are made,
`(hset-buckets)` of `class/hset/class.inc`: 7 asked for is 8, 509 is 512. The
bucket is then the low bits of the hash, a subtract and an AND. No field is
added, the count less one is the mask.

That stands on the low bits of the hash being good ones, so they were counted
before any code was changed. A string's hash, with its last mix, spreads the
boot environment's 1,190 names over 512, 32 and 8 buckets as evenly as chance
would, and so the assembler's counted labels and the names of the registers.
A number's is a full mix. An object with no hash of its own gives its address,
whose low three bits are 0: a map of many buckets keyed by such objects would
use an eighth of them. Nothing does that today, and it is a care point.

### The results

A full build on one node, before and after, turn about, each built twice
first:

| Machine | Before  | After   | Change                              |
|---------|---------|---------|-------------------------------------|
| M4      | 0.336 s | 0.329 s | 2.0% faster, every run of 9 better  |
| x64     | 0.752 s | 0.734 s | 2.4% faster, every run of 6 better  |
| Pi 4    | 3.53 s  | 3.52 s  | none proven, the runs overlap       |

On the M4, where a divide is about a nanosecond, most of the gain is the
assembler's scope. On the x64 it is the mask, and the scope's buckets paid
there only once choosing one cost no divide: with the divide 7 buckets timed
the same as 1. `(get sym env)` of a map of 31 buckets went
from 35.6 ns to 29.2, a symbol of the boot environment from 41.4 to 28.8, and
`(sym str)` of a name that is there, over the 27,177 words of seven of the
tree's source files, from 59.2 ns to 48.8. The same on the M4 is 26.5 to
24.9, and on the Pi 4 237 to 235, no change.

### The search makes no call

Section 4.2's `(hmap-search)` kept to fixed registers and called `:hset
:bucket` for a map of many buckets. So each user of it moved the lisp object
and its args out of the way first, and a lookup that reached the boot
environment made a call. The emitter now takes its registers, and the labels
for found and not found, from the code that uses it:

*	The bucket of a map of many is chosen in line, by the hash the key
	keeps: a load, a subtract and an AND. `:hset :bucket` is called only
	for a key not hashed yet, round a push of what it trashes.

*	The key's slot is made an offset in bytes once, for all the scopes
	walked, and tried against the bytes a bucket holds. No end pointer is
	made till a scan wants one.

*	Found and not found are the user's own labels, so nothing is tested
	again on the way out.

`:lisp :repl_eval` leaves the lisp object and the form where they came.
`(. obj :method)`, two lookups, the class and then the method of it, leaves
the lisp object and the args where the apply takes them, and asks `:obj
:inst_of` only of an object whose vtable is not `:hmap`'s own. `:hmap :pfind`,
`:pinsert`, `:search`, `:get` and `:set`, and the bindings of `(get)`,
`(def?)`, `(defq)` and `(setq)`, are the same emitter, in line.

`:pset :pfind` and `:pmap :pfind` were two copies of 73 lines that differed
in the size of an entry. They are one emitter, `(pset-find)` of
`class/pset/class.inc`, made of three smaller: the look at the slot, the scan
by address, the note of where the key was found. `(pfind)` of a `:pmap` by a
symbol, which is every `(case)`, is those three in line in its binding: the
slot, once, then the scan, and no call for either.

Against the tree as the mask left it, turn about:

| Machine | Before  | After   | Change                              |
|---------|---------|---------|-------------------------------------|
| M4      | 0.330 s | 0.322 s | 2.5% faster, every run of 9 better  |
| x64     | 0.737 s | 0.721 s | 2.2% faster, every run of 6 better  |
| Pi 4    | 3.52 s  | 3.54 s  | none proven, the runs overlap       |

The 65 lines of the map benchmarks, as one figure, are 6% faster on the M4
and 9% on the Pi 4. A symbol found three lambdas up went from 8.4 ns to 6.1
on the M4. A symbol of the boot environment went from 200 ns to 145 on the
Pi 4. `(. obj :method)` went from 57 ns to 47 on the x64.

### One loop, three speeds

On the x64 the same benchmarks were 2% faster as one figure, and a dozen of
their lines were slower, in every round. The worst was `(pfind)` of a symbol that is
not in a map of 64: 45 ns before, 72 after. That is the scan loop, four
instructions, and they are the same four as before.

So the binding was built moved, by a jump over a few bytes at its entry, and
nothing else changed:

| Moved by   | Not there, 64 in it | Not there, 16 in it | `(case)`, no key of 8 |
|------------|---------------------|---------------------|-----------------------|
| (before)   | 45 ns               | 34 ns               | 44 ns                 |
| 0 bytes    | 72 ns               | 39 ns               | 43 ns                 |
| 4 bytes    | 45 ns               | 34 ns               | 39 ns                 |
| 10 bytes   | 58 ns               | 36 ns               | 41 ns                 |
| 16 bytes   | 45 ns               | 33 ns               | 39 ns                 |
| 22 bytes   | 46 ns               | 34 ns               | 39 ns                 |
| 28 bytes   | 45 ns               | 33 ns               | 40 ns                 |

One loop is 45, 58 or 72 ns by where it lies. In four places of six the new
code is level with the old where it misses and a tenth faster through a
`(case)`. A sweep of another scan loop on that CPU, a byte at a time, had
found it slow where a compare and its branch cross a 32 byte boundary or end
on one, and where the loop lies across a 64 byte line. The code was not
aligned for either. The build as a whole, thousands
of loops each where it fell, was faster in every run all the same.

### No branch on a boundary

An Intel CPU from Skylake on does not keep, in its cache of decoded
instructions, a jump, a call or a return that crosses a 32 byte boundary or
ends on one, nor a compare and the branch fused to it. It decodes them again
each time round. That is the 45 and the 72.

So the x86_64 translator does not make one. The routine of each op that ends
in a branch is called through a wrapper: if what it made lies across a
boundary or ends on one, the output is put back to where the op started, made
up to the boundary with no-ops, and the routine called again. The translator
goes over a function till its labels stop moving anyway, so the no-ops are
only more bytes for the passes to settle.

That works only if the translator knows where a boundary is, and it sees a
function from its own first byte. So a function has to start on 32 wherever
it is put: in its file, in a boot image and in a block the loader packs. And
only on an x86_64. `(vp-calign)` is an op that says align to the code
alignment of the CPU and does not say what that is: the x86_64 translator
makes it 32 and every other one a pointer's size, as it was. `(def-func)` has
the entry and the end of a function on it, the maker of a boot image pads by
the same figure, and the loader has it in a register by a constant the
translator fills in. The VP of a function is still one VP for every CPU, and
on an arm64, a RISC-V, a LoongArch and the VP64 every function file a build
makes, the loader's too, is byte for byte what it was, the translators
themselves apart.

The two parts were tried apart on the x64, each against the build before:

| The build                         | Boot image | Full build | Map benchmarks |
|-----------------------------------|------------|------------|----------------|
| Before                            | 70.8 KB    | 0.7215 s   |                |
| Functions on 32                   | 79.1 KB    | 0.7172 s   | 1.8% faster    |
| Functions on 64                   | 84.2 KB    | 0.7172 s   | the same       |
| On 32, and no branch on a boundary | 84.9 KB    | 0.7047 s   | 11.7% faster   |

Putting functions on a boundary gains nothing by itself. The rule is the
gain, and 32 is all it asks. As it was landed, turn about with the build
before, a full build went from 0.7195 s to 0.7038, 2.2% faster and every run
of six better, and the map benchmarks came out 15.6% faster as one figure, 52
of their 65 lines faster in every round and 2 slower. On the Pi 4 a build is
3.56 s before and 3.54 after and the benchmarks the same to half a percent.

And the binding moved the same six ways again, without the rule and with it:

| Moved by | Found, 64 in it | `(case)`, no key of 8 | Not there, 64 in it |
|----------|-----------------|-----------------------|---------------------|
| 0 bytes  | 29 ns, 22 ns    | 43 ns, 34 ns          | 72 ns, 48 ns        |
| 4 bytes  | 28 ns, 22 ns    | 39 ns, 36 ns          | 45 ns, 49 ns        |
| 10 bytes | 29 ns, 22 ns    | 41 ns, 34 ns          | 58 ns, 49 ns        |
| 16 bytes | 30 ns, 23 ns    | 39 ns, 34 ns          | 45 ns, 49 ns        |
| 22 bytes | 29 ns, 22 ns    | 39 ns, 34 ns          | 46 ns, 36 ns        |
| 28 bytes | 29 ns, 22 ns    | 40 ns, 34 ns          | 45 ns, 36 ns        |

A lookup that finds its key no longer has a place it is slow at. The scan
loop still has two speeds, 36 ns and 49: that is the other effect, a loop of
four instructions lying across a 64 byte line, and no rule for it has been
tried yet.

A build makes more bytes for it, a fifth more in the boot image, no-ops and
the space before each function's entry and after its end. On an x64 a
function's speed no longer moves with what was built before it.

### What was learned

*	Count the ways out, not the calls. Section 8's count said the scan was
	long. This one said who it was long for: a search that does not find,
	in one kind of scope.

*	A control that moves the code and changes nothing else. On the Pi 4
	twenty benchmark lines of code the change does not touch, `(pfind)`
	and `(case)` among them, came out 10 to 20% slower, twice. The old
	code was built again with the new code's extra bytes in it, run and
	thrown away, so that every function after them sat where the new
	build puts it. It was slower on the same lines by the same amount.
	The cost was 56 bytes of position, not the change, and without the
	control it would have been charged to the change.

*	One name is not a measure. `(sym str)` of one name was 18% slower on
	the Pi 4 after the change and the control did not explain it. With
	512 buckets where there were 499 that name has other neighbours in
	its bucket. Over 27,177 names it is the same.

*	On the x64, move it before believing it. A line slower there after a
	change is the change, or its place: built again a few bytes along,
	the same code was 45 ns, 58 and 72.

*	Ask what the hash is before masking it. A count that is a prime
	forgives a poor hash and a power of two does not.

*	Try the parts of a fix apart. Aligning every function cost a tenth
	more bytes and gained nothing. The rule for a branch, which needs the
	alignment to stand on, was the whole of the gain.

*	An op that does not say its number. The alignment an x86_64 needs is
	not what an arm64 needs, and the VP is made once for both. So the op
	names what is wanted and each translator gives its own figure.

## 15. A Function in Another Environment

`(callback f env arg ...)` runs a function a library was given with the
names of who gave it. It was a macro, an `eval` in that environment of a
quasi-quoted `apply`: two lists made and let go of for each call, and
three natives entered. It is one native, `:lisp :lisp_callback`,
`class/lisp/lisp_apply.vp`. Nanoseconds on an M4, one node, the best of 11,
some 21 of each of the first four being the loop round it:

| Call                        | Macro | Native |
|-----------------------------|-------|--------|
| straight, one argument      | 30    | 30     |
| `callback`, none            | 102   | 39     |
| `callback`, one             | 109   | 44     |
| `callback` of a native, two | 356   | 49     |
| `Fmap` `:each`, an entry    | 140   | 74     |
| `Fset` `:each`, an entry    | 95    | 32     |

*	**The arguments are not copied.** They are the native's own list from
	the third on, so the list is begun two places later while a lambda
	runs, and put back after. Nothing keeps that list: `&rest` and `&most`
	are slices. The error of a lambda that could not take its arguments
	does, so then the first two are taken out for good.

*	**A native may keep its list,** `(list)` gives it back, so one of
	those is given a list of its own, as is any call by `apply`, whose list
	is another's.

## 16. Where to Look

| What                                         | Where                            |
|----------------------------------------------|----------------------------------|
| The evaluator, args, special forms, lambda   | `class/lisp/repl_eval.vp`        |
| `(progn)` and the flow forms                 | `class/lisp/lisp_progn.vp`       |
| `(apply)`, `(callback)`, `(. obj :method)`   | `class/lisp/lisp_apply.vp`       |
| `:env_push`, `:env_pop`, `:env_bind`         | `class/lisp/env_bind.vp`         |
| `(lisp-this)`, `(lisp-bind-fresh)`           | `class/lisp/class.inc`           |
| The two chains, `+lisp_args_pool`, `+lisp_env_pool` | `class/lisp/struct.inc`   |
| `(hmap-search)`                              | `class/hmap/class.inc`           |
| `(pset-find)`, `(pset-slot)`, `(pset-scan)`  | `class/pset/class.inc`           |
| `(class/obj/deref-live)`                     | `class/obj/class.inc`            |
| The boot environment's buckets               | the end of `class/lisp/root.inc` |
| The assembler's function scope in buckets    | `(def-func)`, `lib/asm/func.inc` |
| A count of buckets made a power of two       | `(hset-buckets)`, `class/hset/class.inc` |
| The optimiser's stack slot tracking          | `lib/asm/vpopt.inc`              |
| The iterators                                | `class/seq/lisp_pling.vp`        |
| `:list :clear`                               | `class/list/class.vp`            |
| `relies`, `bench`                            | `cmd/`                           |
| The benchmark modules                        | `tests/bench/`                   |
| The sort of a scan line's edges              | `gui/canvas/fpoly.vp`            |
| The call, phase by phase                     | [Keeping It Hot](keeping_it_hot.md) |
