# Bedrock

Read this before any work on the tree, by Claude or any other agent. Each
fact here was tried in the REPL. Where you remember otherwise, this holds.
The why and more of each: `docs/ai_digest/lisp_traps.md` and
`lisp-disciplines.md`; how the facts fit together, family by family, and
the tools that bridge the families: `docs/ai_digest/core_families.md`.

## Never guess, run it

*	What a form does or gives is settled by running it, never from memory
	of other Lisps: `echo "lisp -r (print (find {b} {abc}))" | ./run_tui.sh
	-n 1 -u Test -a -f`. A claim about the language not tried so is not a
	finding. A command line is a pipe, cut at every `|`, the next command
	given to any node, and every `!`, the next pinned to the same node
	(`docs/ai_digest/task_pipelines.md`); so a form with `map!` or `(!)` in
	it goes in a file, run by `lisp -r (import {tests/scratch/x.lisp})`.

*	**`""` and `{}` both make a string,** each may hold the other, `"a {b}
	c"`, `{x "y" z}`, and the reader does the same escapes in both: `\n`,
	`\t`, `\\` and `\q` for a `"`. On a `lisp -r` command line the
	terminal takes every `"` as its own quote, even inside `{}`: write
	strings there with `{}` and `\q`, and single quote the host's `echo`
	so the backslashes reach it.

## Values

*	**Only `:nil` is false.** `0`, `""`, `'()` and `(list)` are true: ask
	`empty?` or `nempty?` of a sequence, never the value. But `:nil` is a
	symbol, a symbol a string of four characters: `(nempty? :nil)` is
	`:t`, `(length :nil)` 4 and `(elem-get :nil 0)` `":"`, though `first`
	to `last` give `:nil` of it and `rest` `()`. Of what can be `:nil`, a
	`some`, a `find`, a `get`, a `first`, ask the value itself, never
	`nempty?` of it.

*	**`xxx?` is of the class or any built on it, `xxx??` of that class
	only.** `xxx?` gives the depth in the type chain or `:nil`, and a depth
	of `0` is true: `(num? 1.5)` is `0`, a fixed being a num. A symbol is a
	string, `(str? 'a)` is true, `(str?? 'a)` is `:nil`; a map is a list,
	`(list? (Fmap))` true, `(list?? (Fmap))` `:nil`.

*	**`=` is not `eql`.** `=`, as `<` and the rest, is of numbers only,
	any count of them, by value; anything else is `wrong_types`. Of
	doubles it is IEEE: `0.0` and `-0.0` are `=`. `eql` is of two objects
	of any kind: a number by its bits, so those two are not `eql`, a
	string by its text. Every vector, `:array` and all built on it,
	`:list`, `:nums`, `:fixeds` and the rest, by `:array`'s one test: the
	same object, or the same class and length with the same bits in every
	slot. A `:nums` holds its numbers in its slots; a `:list` holds object
	addresses, so each must be the very same instance. A number written in
	the source is one object wherever it is read, so `(eql (list 1 2)
	(list 1 2))` is `:t`; a number worked out, a string or a list inside
	is another instance. A map or set is itself only. `find` uses `eql`.
	There is no `eq`. `hash` of a list is its address. Equality for lists
	of references is the application's to write; the usual one compares
	what they print, `(eql (str a) (str b))`.

*	**`/=` and `nql` likewise.** `nql` is `(not (eql a b))`, and is
	written so. `(/= a b)` is `(not (= a b))`, but `(/= a b c)` is that
	all differ: `(/= 1 2 1)` is `:nil`. `check` finds the `(not ...)`.

*	**There is never any automatic coercion.** A class built on another
	stands in for it, as polymorphism, but no value is ever turned into
	another kind. `1` is read a `:num`, `1.0` a `:fixed` (16.16), `1.5d`
	a `:double`. Arithmetic on two kinds is an error,
	`wrong_types`. A compare of two kinds is not: it compares what each
	holds as it is, so `(= 1 1.0)` is `:nil`, `1.0` held as 65536, and
	`(= 0 0.0)` is `:t` only because both are held as 0. Change one
	first: `(n2q 1)`, `(n2i 1.5)`, `(n2d 1.5)`. A number put in a vector
	of another kind is no error either, its bits go in as they are:
	`(fixeds 1)` is `0.00002`, and `push`, `elem-set` and `fill` are the
	same. `check`'s `kind` rule finds one that can be seen, a 0 too: it
	is `0d`. A double no fixed can hold is written as it is,
	`1.0717967697244912d`, never as its bits.

*	**A written number says its kind.** `1` is a `:num` and `1.5` a `:fixed`.
	A letter last says another: `1d` `1.5d` a `:double`, `1f` `1.5f` a
	`:float`, `1q` a `:fixed`. An exponent with no letter is a `:double`,
	`1e9`, `1.5e-3`, and goes with any of them, `1.5e-3f`. Each is the one
	instance of it, as a `1` is, so none needs a `(const)`. Hex is as it was,
	`0x1d` a `:num`. The reader takes every letter and digit after a first
	digit, and leaves out the rest from one that is no digit, without a word:
	`1.2.3` is `1.2`, `12ab` is `12`, `check`'s `number` rule finds those.
	`(n2d 0.05)` is not `0.05d`: it is the nearest fixed to 0.05 made a
	double, 0.0500030517578125d.

*	**A number printed is read back the same to the bit,** of every kind, alone
	or in a vector: a double is the fewest digits that are it, `0.1d`,
	`1.0e21d`, without end `1e999d`, not a number `0nand`.

*	**A quoted list is one list,** the same every time the code runs:
	`(list)` for one to change.
	And a name in it stays a name, a `+constant` too: `(find n '(+a +b))`
	of a number finds nothing, and says nothing. `(list +a +b)`.
	And `(apply list x)` is `x` itself, not a copy, a `push` to it is a
	push to `x`: `(cat x)` is another.

*	**`first` `second` `third` `last` `rest` `most` forgive; `elem-get`
	does not.** Of a sequence too short the first four give `:nil`, `rest`
	and `most` an empty one; `(elem-get s i)` out of range is an error,
	`not_valid_index`. So `(first s)` `(second s)` `(third s)` and `(last s)`, never
	`(elem-get s 0)` `1` `2` or `-2`: natives, and they say more. Index -1 is
	the end, -2 the last element: `(slice s 1 -1)` is all but the first.
	`bind` is strict too: the count must be exact, `wrong_num_of_args`,
	unless `&optional` (those missing `:nil`) or `&rest`; `&` skips one,
	in a `bind` and in any lambda's parameters, nested or not, `(lambda
	(& (& b &ignore)) b)`; never `_`, which binds a symbol named `_` and
	is no skip. A pattern ending in skips ends in `&ignore`.
	And `:nil` is a symbol, a string: `(each f :nil)` calls f on `":"`
	`"n"` `"i"` `"l"`, `(length :nil)` is 4. An optional list missing is
	walked as `(ifn x '())`.

*	**`(unique s)` drops only a repeat next to its like:** `(unique '(1 1 2
	1))` is `(1 2 1)`. Sort it first, `(unique (sort (cat s) (const cmp)))`.

*	**`(char n width)` is 8 bytes at the most,** whatever `width` says and
	with no error: `(length (char 0 48))` is 8. Longer is a `cat` of them.

*	**`(length)` of an `Fmap` or `Fset` is its buckets,** whatever it
	holds; `(. m :size)` is how many it holds. A map gives its entries in
	no order.

## Iteration

*	**The iterators are the engine: reach for them before any loop.**
	`each` `map` `some` `every` `notany`, and backwards `reach` `rmap`
	`rsome`, take any number of sequences of any kind at once, a `:str`, a
	`:list` and a `:nums` together, and give the lambda one element of
	each, the slice at index `(!)`, to the end of the shortest: `(map list
	{ab} (list 1 2 3))` is `(("a" 1) ("b" 2))`. No zip, no `(while)` over
	`elem-get`. They are the natives `each!` `map!` `some!` `reduce!`
	`filter!`, which take the sequences as a list and a range, `(map! f
	(list s ...) [start end out])`: the end not taken, a negative index
	from the end, and a start past the end walks back, `-1 0` all of it
	last first, which is what `reach` and `rmap` are; `(map! f (list
	{abcdef}) 4 1)` is `("d" "c" "b")`. `some!` alone has a mode before
	its range, `(some! f seqs [mode start end])`, `:nil` as `some`, `:t`
	as `every`: `(some! f '() :nil 0 n)`, never `(some! f '() 0 n)`, which
	takes 0 for the mode and n for the start, walks nothing and gives
	`:nil`, no error. `reduce` and `filter`, and
	`filter!`, are of one sequence. The lambda takes one argument a
	sequence: `(# (!))` takes none, and fails.
	`(lines! f stream)` is a `some!` of a stream's lines: it stops at the
	first line `f` gives other than `:nil`, and gives that; to walk every
	line, `f` gives `:nil`.

*	**A start of `:nil` is no start:** `(reduce f '(1 2 3) :nil)` begins
	with the 1, as `(reduce f '(1 2 3))` does, so what may be `:nil` at
	first has a start of its own, `(list far :nil)`. And `(times n ...)`
	of a negative `n` does not end: a count worked out as one less another
	goes through `(max 0 ...)` if it may be under.

*	**`(slice s i j)` takes the same range, and copies.** The end not
	taken, a negative index from the end, a start past the end backwards:
	`(slice {abcdef} 4 1)` is `"dcb"`, `-1 0` any sequence reversed. An
	iterator given the range walks the same elements with no copy, `(each!
	f (list s) i j)`, never `(each f (slice s i j))`, which `check`'s
	`copy` finds; but there `(!)` is the index in `s`, from `i`, not 0.

*	**`(splice s1 s2 idxs)` builds one sequence from ranges of two,** in
	one native call, where `(cat (slice ...) x (slice ...))` makes a copy
	of each piece. `idxs` is a `:nums` of start and end pairs, the pairs
	taking from `s1` and `s2` in turn, each a range as `slice`'s, a start
	past the end backwards: `(splice {abcdef} {XY} (nums 0 3 0 2 3 6))` is
	`"abcXYdef"`, an insert; `(nums 0 2 0 0 4 6)` with `{}` deletes,
	`"abef"`; `(splice {abc} {xyz} (nums 0 3 3 0))` is `"abczyx"`.

## Things get names, macros do the work

*	**A second is `+second`,** of `root.inc`, in the microseconds every
	sleep, wait and `(pii-time)` is in: `(task-sleep (* 5 +second))`,
	`(/ +second 60)`; `+double_second` of `lib/consts/numbers.inc` to make a
	time a double's seconds. Never `5000000`. `check` has `time` for it, and
	`fields` for a record's fields read side by side with no `(enum-bind)`.
	A kind a shader is given is a name of a file both import, asked for by
	`lib/gpu/shaders/kind.shader`, and `halves` finds one by its number.
	A seek is from `+from_start`, `+from_here` or `+from_end`, and `coded`
	finds a number given where a call takes such a name, the mask of a
	`(bits?)` too.

*	**No bare number stands for a thing.** A record's fields, a set of
	kinds and a set of flags each have an `(enums)` or a `(bits)`, made
	where the record is, `lib/class/struct.inc`, and all that touch it go
	by the names. The macros then write the best code there is for each
	use, and a field added or moved moves everywhere:

	```lisp
	(import "lib/class/struct.inc")
	(enums +rec 0 (enum rung slot at turn))
	(enums +rung 0 (group small (enum leaf wall floor)) (group whole (enum mass)))
	(bits +kind 0 (bit part ground whole))
	(defq rec (list +rung_wall "a" 7 8) mask (bit-mask +kind_ground +kind_whole))
	(enum-bind +rec rec rung at)		;rung 1, at 7
	(elem-set rec +rec_turn 9)
	(within rung +rung_small)			;:t
	(bits? mask +kind_part)				;:nil
	```

	So never `(elem-get rec 5)`, `(slice spin 3 7)`, `(<= 0 rung 2)`, a
	mask of `2` or `-1`, a `4` that is how many walls. `+name_size`, and a
	group's `_first` and `_last`, are the counts and ends. Read your own
	added lines for one before they are run. The costs and the traps:
	`lisp-disciplines.md`.

## Names and scope

*	**Scope is dynamic.** A function runs in its caller's environment and
	keeps nothing: no closures. Pass what it needs.

*	**So a local hides a function from everything called under it.** A
	parameter named `num`, `str`, `list` or the like is found first by any
	library code the function calls that uses that function, however deep:
	Flight's child had `(defun make-part (key mbox num ...))`, a field made
	in it assembled its native code the first time, and the assembler's
	`(num (!))` called the part's number, 9, and the child died. It shows
	only the first time the deep code runs, so a warm cache hides it. Name
	locals so they are no built in function.

*	**A function given under the name it calls calls itself.** Low Water's
	`(block s (lambda (x y out) (put x y (+ out 0.1))) ...)`, `block`'s own
	parameter being `put`: run in there, its `put` is itself, for ever, and
	the node dies with a segmentation fault and no error, its last prints
	lost. That is not a stack too small for the work. `callback`, next, is
	the cure.

*	**A library that calls a function it was given runs it by `callback`,**
	`(callback f caller arg ...)`, `caller` its `(penv)`, asked for on the
	way in, before any lambda of its own. Called straight, `(f arg)`, it
	finds the library's locals first: a caller's `section`, `at` or `s`
	was `(sweep-along)`'s own till 2026-12-22, and each caller named round
	it. Nothing is captured, the caller's scope is there all the while.
	It is a native, its arguments worked out as any call's are, and `f` is
	the function itself: a form that would give one, or its name quoted, is
	`not_a_function`. A `(static-qq (lambda ...))` inside a quasi-quote is
	such a form, never expanded there: name the function above, `,opt-repl`.

*	**`defq` makes a local of the function it runs in,** even with the
	name of one outside; `setq` sets the binding already there, outside
	too. A `defq` meant to add to an outer count counts nothing.

*	**The REPL is read, expand, prebind, evaluate, a top-level form at a
	time,** a file as at the prompt. Prebind puts in the form what each
	symbol is bound to now: every `+name`'s value, every function's
	function. So:

	*	A `+name` is a constant only to the forms read after the one that
		makes it: declare it first, in a form of its own. In that same form
		it is still looked up as it runs. Once bound, `(defq +a 2)` is read
		`(defq 1 2)`, an error, `not_a_symbol`. A list constant is quoted
		twice, `''(1 2 3)`, or it is put in as a call. `(const f)` only
		evaluates f at macro expansion and puts its value in its place, so
		the same holds of it: a list it makes is run as a call,
		`(const (list (list 'a 0)))` as `((a 0))`, `symbol_not_bound` `a`
		as it runs, past the lint; write `'((a 0))`. A `doubles` or `nums`
		it makes is its own value.

	*	A call read after its function exists is bound to that function:
		`redefun` does not reach it, a call read before the function
		existed sees the new one. `defun` of a name already bound is an
		error. A `defun` is at the top level, where prebind sees it.

	*	A local called as a function, `(lambda (op) (op a b))`, is not the
		local if a function of that name is bound as the form is read: the
		head of the form is that function by then, and the local is never
		looked at. Give such a local a name no function has, or call it by
		`(apply op (list a b))`. A file's short helper names are the ones
		that do it, see the VP assembler's notes on a file's prefix.

	*	A key of `case` that starts with `+` is that value. A name in a
		parameter list must not be a macro's. In a module a function calls
		only what is above it, and is given as a value by `(const f)`.

*	**`(# ...)` takes exactly the `%n` it names;** with no `%0`, none.

*	**`(exec form)` runs a form that was read or built, `(eval form)` does
	not expand its macros:** `(eval '(when :t 5))` is `(#if :t 5)`,
	`(exec '(when :t 5))` is 5.

## Errors

*	`(catch form handler)`: the handler has the error as `%0`, its text,
	and `%1` to `%7` its parts: description, name (`:nil` for a `throw`),
	object, script, file, line, frame; there is no `_`. A handler that
	gives `:nil` throws the error on, any other value is the catch's. Every error's text holds `Repl:`
	and `Frame:`, so match an error by its own words.

## The tree

*	**Every file you write passes `check`, `brackets` and `forward`,**
	run on it with nothing said: `check` holds many of these rules by
	machine, `(not (eql ...))` for `nql`, `(elem-get s 0)` for `(first
	s)`, names, style. What it finds is put right, never argued with.

*	Names: functions and macros `kebab-case`, variables `snake_case`,
	`+constant`, `*global*`, `:key`; the chrysalisp skill's naming rules.

*	**Layout: indent with tabs, never spaces,** in code and in a doc's
	code blocks alike; no space or tab at a line's end; every file ends
	with a line feed; `check -c layout` holds it. In a doc, a blank line
	before every item of a list, a sub-item's too, the tree's style,
	though the Docs app shows a packed list as a list; `check -c bullets`
	holds it. Change only the lines the job is of: never re-indent,
	re-wrap or tidy one you were not asked to.

*	A VP class is written with its colon, `:fixeds`, `:list`, `:hmap`;
	`(fixeds 1 2)` is the Lisp function that makes one, not the class.

*	A test waits for the event it tests, never a time, and touches only
	what it made; the chrysalisp-tests skill.
