# ChrysaLisp Lisp Disciplines

Part of the `chrysalisp` skill. These rules are mandatory for any Lisp code you
write or review. Each has its own heading, with the reason for it and worked
examples. `SKILL.md` carries a one line summary of each.

## Contents

*	[Tab Style](#tab-style)

*	[Indentation and the `fmt` Command](#indentation-and-the-fmt-command)

*	[Sensible `defq` and `setq` Line Wrapping](#sensible-defq-and-setq-line-wrapping)

*	[Type-Dependent Equality with `eql`](#type-dependent-equality-with-eql)

*	[Multi-Argument (N-ary) Comparisons & Range Checks (`<=`, `=`, `>=`, `<`, `>`, `/=`)](#multi-argument-n-ary-comparisons--range-checks------)

*	[Dynamic Scoping (No Lexical Closures)](#dynamic-scoping-no-lexical-closures)

*	[Manual Scope Control (`env-push` / `env-pop`)](#manual-scope-control-env-push--env-pop)

*	[Destructuring & Tuple Unpacking (`bind` vs Manual `elem-get`)](#destructuring--tuple-unpacking-bind-vs-manual-elem-get)

*	[A Record's Fields Are Named, by `(enums)` and `(bits)`](#a-records-fields-are-named-by-enums-and-bits)

*	[DO NOT Shadow Built-in Function Names](#do-not-shadow-built-in-function-names)

*	[Sensible Line Wrapping for `defq`, `setq`, and `bind`](#sensible-line-wrapping-for-defq-setq-and-bind)

*	[Static `'()` vs Independent `(list)`](#static--vs-independent-list)

*	[Control Flow and Error Prevention](#control-flow-and-error-prevention)

*	[Conditionals & Branching (`if`, `ifn`, `when`, `unless`)](#conditionals--branching-if-ifn-when-unless)

*	[Lists as LIFO Stacks & The Rocinante Collector Pattern](#lists-as-lifo-stacks--the-rocinante-collector-pattern)

*	[Pragmatic Lambda Usage (`#` vs `lambda`)](#pragmatic-lambda-usage--vs-lambda)

*	[Variable Binding and Shadowing](#variable-binding-and-shadowing)

*	[Object Syntax & Sensible Wrapping](#object-syntax--sensible-wrapping)

*	[Anaphoric Loop Index `(!)`](#anaphoric-loop-index-)

*	[Short Anaphoric Lambdas `(# ...)` vs `(lambda ...)`](#short-anaphoric-lambdas---vs-lambda-)

*	[Compile-Time Constants](#compile-time-constants)

*	[Top-Level `defun` Definitions (Prebinder Rule)](#top-level-defun-definitions-prebinder-rule)

*	[GUI Application Event Loop Pattern](#gui-application-event-loop-pattern)

*	[NEVER Run GUI Code from TUI or Test Environment](#never-run-gui-code-from-tui-or-test-environment)

*	[Short-Circuiting, Embedded Binding, and Branching (`and` / `or`)](#short-circuiting-embedded-binding-and-branching-and--or)

*	[Spans and Parts of Sequences (`each!` and Friends, No `range`)](#spans-and-parts-of-sequences-each-and-friends-no-range)

*	[No Recursion, a `(list)` Is the Stack](#no-recursion-a-list-is-the-stack)

*	[Characters Are Literals](#characters-are-literals)

*	[Time with `time-it`, Never by Hand](#time-with-time-it-never-by-hand)

*	[Traps](#traps)

*	[Use What Is There, and Grow the Tools](#use-what-is-there-and-grow-the-tools)

*	[Ownership Is a Tree, Back Links Are Weak](#ownership-is-a-tree-back-links-are-weak)

*	[Mail Is Unordered, Mailboxes Are Cheap](#mail-is-unordered-mailboxes-are-cheap)

*	[Messages Drive, Inactivity Dissolves](#messages-drive-inactivity-dissolves)

*	[A Matrix Is Made from Its Raw Variables](#a-matrix-is-made-from-its-raw-variables)

## Tab Style

Always use leading 4-space tab characters for indentation
in source code and documentation, with spaces afterwards if needed.

## Indentation and the `fmt` Command

The indent of a line comes from the structure alone. These are the rules the
`fmt` command applies, and the rules most of the tree already follows, so
write new code this way.

*	A line is one tab in from the line its enclosing form opened on. Not
	lined up under an argument.

	```vdu
	(defun f (a)
		(print a)
		(if a
			(print 1)
			(print 2)))
	```

*	Where several forms open on the one line, each is a tab further in than
	the one around it. The indent then shows which form owns a line. Here
	the body of the `lambda` is two tabs in, and the rest of the arguments
	of the `reduce` one tab in.

	```vdu
	(defq moves (reduce (lambda (out (dx dy key))
			(defq nx (+ x dx) ny (+ y dy))
			(push out (list nx ny key)))
		(list (list -1 0 +fkey_left) (list 1 0 +fkey_right))
		(list)))

	(when (and (first-test a)
			(second-test b))
		(print a))
	```

*	VP block forms, `(vpif)` `(loop-start)` `(switch)` and the like, indent
	the lines between them. `(else)` `(vpcase)` `(vp-label)` sit one back.
	`(validatecase)` adds no indent, what is in it sits where it would
	without it.

*	No line starts with a close bracket, they gather on the line above.

The `fmt` command, `lib/text/format.inc`, is an experiment and is parked.
Do not run `fmt -w` or `make fmt` on the tree, and do not treat its output
as the standard. The indent rules above are how the source is written by
hand, and stand without it.

*	The source scanners and the doc builder read a line at a time, and take
	a line that starts with `defun`, `defmethod`, `ffi`, `dec-method` and
	such to be one. So never start a line of data, or of a string, with one
	of those words.

## Sensible `defq` and `setq` Line Wrapping

Do not place only one variable setting per line when defining multiple
variables with `(defq ...)` or mutating with `(setq ...)`. Putting one
variable-value pair per line is excessive and inflates line count.
Pack related variable-value pairs onto lines up to a reasonable column width
(~80-100 characters) and flow across lines cleanly:

	; Good: Flowed, logically grouped variable settings
	(defq +font_title (create-font "fonts/OpenSans-Bold.ctf" 14) +font_btn (create-font "fonts/OpenSans-Regular.ctf" 13)
		+font_bold (create-font "fonts/OpenSans-Bold.ctf" 13) +font_small (create-font "fonts/OpenSans-Regular.ctf" 11)
		*config* :nil +config_version 100 *config_file* (cat (get :home *env*) "news.tre")
		*selected_category* "top" *selected_id* 0 *current_stories* (list))

	; Avoid: 1 variable pair per line bloating vertical space
	(defq
		+font_title (create-font "fonts/OpenSans-Bold.ctf" 14)
		+font_btn (create-font "fonts/OpenSans-Regular.ctf" 13)
		*config* :nil
		+config_version 100
		*selected_category* "top")

Combine local variable bindings within functions rather than writing multiple
consecutive `(defq ...)` calls:

	; Good: Combined and flowed
	(defq idx (!) is_selected (= id sel_id) card_flow (Flow) title_btn (Button)
		meta_flow (Flow) score_lbl (Label) meta_lbl (Label))

## Type-Dependent Equality with `eql`

*	`eql` is not `=`: `=` is of numbers only, by value, IEEE for doubles,
	so `0.0` and `-0.0` are `=`; `eql` is of two objects of any kind, a
	number by its bits, so those two are not `eql`, a string by its text.

*	Every vector, `:array` and all built on it, `:list`, `:nums`,
	`:fixeds`, `:doubles` and the rest, is compared by `:array`'s one
	test: the same object, or one of the same class and length with the
	same bits in every slot. A `:nums` holds its numbers in its slots; a
	`:list` holds object addresses, so each must be the very same
	instance. A number written in the source is one object wherever it is
	read, so `(eql (list 1 2) (list 1 2))` is `:t`, but a number worked
	out, `(+ 1 1)`, a string or an inner list is another instance: it is
	all the address in each element's slot. `hash` of a list is of its own
	address. What equality a list of references needs is the
	application's to decide and write, by design.
	The usual answer is to compare what they print, `(eql (str a) (str
	b))`, as the test suite's `equal?` and `assert-list-eq` do: a string
	prints quoted and a symbol bare, but a `:list` and a `:nums` of the same
	numbers both print `(1 2)`.
	A map or a set (`:hmap`, `Fmap`, `Fset`) is itself and no other. To test
	list content equivalence, use:

	(and (= (length l1) (length l2)) (every eql l1 l2))

## Multi-Argument (N-ary) Comparisons & Range Checks (`<=`, `=`, `>=`, `<`, `>`, `/=`)

*	All comparison operators accept an arbitrary number of arguments:
	`(= a b c ...)`, `(<= a b c ...)`, `(< a b c ...)`, `(>= a b c ...)`.

*	*Range & "Within" Tests (Never `(and (>= ...) (<= ...))`):*
	Never write multiple comparisons joined by `and`:
	```lisp
	;; ANTI-PATTERN (evaluates id twice, allocates and executes 'and'):
	(and (>= id +event_city_0) (<= id +event_city_5))
	```
	Always use a single chained comparison:
	```lisp
	;; THE CHRYSALISP WAY (single primitive call, evaluates id once):
	(<= +event_city_0 id +event_city_5)
	```

*	*Named Constants for Event Ranges & Capacity Limits:*
	Never scatter magic numbers (e.g. `50`, `20`) inside event range checks or loops.
	Always declare an explicit named constant for the capacity limit (e.g. `+max_stories 50`),
	and evaluate the upper bound at compile time with flat $N$-ary addition `(const (+ +event_story_0 +max_stories -1))`:
	```lisp
	(defq +max_stories 50)
	...
	(<= +event_story_0 id (const (+ +event_story_0 +max_stories -1)))
	```

*	*Monotonic Ordering:*

	*	`(<= a b c)` tests `a <= b <= c`.

	*	`(< a b c)` tests `a < b < c`.

	*	`(= a b c)` tests `a = b = c`.

	*	`(< -1 idx (length items))` tests `0 <= idx < (length items)` in one step!

## Dynamic Scoping (No Lexical Closures)

Functions and lambdas
execute strictly inside the environment of their caller. They do not
capture defining scopes. All context must be supplied explicitly via
arguments or pre-exist in the caller's environment.

## Manual Scope Control (`env-push` / `env-pop`)

*	`(env-push)` pushes a new empty environment as the current scope.
	This is the module pattern: `(env-push)` ... `(export-symbols ...)`
	`(env-pop)`.

*	`(env-push env)` pushes the given environment instead, linking its
	parent to the current scope. The environment must be parentless: a
	fresh `(env 1)`, or one previously popped. Its bindings then read and
	`setq` as plain variables. There is no `env-tuck`; this replaces it.

*	`(env-pop)` takes no arguments. It restores the parent scope, clears
	the popped environment's parent link, and returns the popped
	environment, ready to be pushed again.

*	Every push must be paired with a pop in the same function or file.
	An unbalanced push leaves the wrong environment current when the
	enclosing function returns.

*	While pushed, `defq` and `bind` define into the pushed environment.
	Declare outer variables before the push and update them with `setq`:

	(defq state (env 1) total :nil)
	(def state 'count 0)
	(env-push state)
	(setq total (++ count))
	(env-pop)

## Destructuring & Tuple Unpacking (`bind` vs Manual `elem-get`)

Always use `(bind '(var1 var2 ...) seq)` to unpack lists, tuples, or function return sequences.
Never write multi-line ladders of `(elem-get seq 0)`, `(elem-get seq 1)` in a `defq`:
```lisp
;; ANTI-PATTERN (manual elem-get unpacking ladder in defq):
(defq sym (elem-get selected_coin 0)
	name (elem-get selected_coin 1)
	price (elem-get selected_coin 2)
	change (elem-get selected_coin 3)
	rank (elem-get selected_coin 4)
	spark (elem-get selected_coin 5))

;; THE CHRYSALISP WAY (single bind statement):
(bind '(coin_sym name price change rank spark) selected_coin)
```

*	**`&` (Single Skip) vs `&ignore` (Trailing Discard):**

	- `&` skips **exactly one** element (1-to-1 placeholder).

	- `&ignore` terminates binding immediately and discards **all remaining** elements in the sequence.
	If a sequence has trailing elements not accounted for in the pattern, omitting `&ignore` causes an `Error: (bind (param ...) seq) wrong_num_of_args !`.
	```lisp
	;; WRONG: (date) returns 7 elements (sec min hr day mo yr dotw),
	;; so (& cmin chr &) only consumes 4 elements -> wrong_num_of_args!
	(bind '(& cmin chr &) (date city_sec))

	;; CORRECT: &ignore consumes and discards all remaining elements:
	(bind '(& cmin chr &ignore) (date city_sec))
	```

## A Record's Fields Are Named, by `(enums)` and `(bits)`

A list kept as a record of fixed fields, read and written one field at a
time, has its fields named, never numbered by hand: Chris, 2026-12-21,
"None of this making mistakes by using item 12 when you should've used
item 11". `(enums name base (enum field ...))` of `lib/class/struct.inc`
binds `+name_field` to each in turn from base, and `+name_size` to the
next; `(bits name base (bit field ...))` binds each a mask, 1, 2, 4...,
`+name_field_bit` its position, 0, 1, 2..., never `(log2 ...)` of the
mask by hand, and `+name_size` to the next bit.
A run of `(defq +xx n)` at the top level is asked what they are, Chris,
2026-12-21: flags one of which or several may be so are `(bits)`; the
slots of a list, or numbers that only have to differ, a mesh's, an
event's, a kind's, are `(enums)`; only a quantity, how many, how far, how
often, stays a `defq`. Trench's mesh numbers were 1 to 10, 30, 40 to
43 and 100, set by hand in five places, its jobs' kinds 0x1000 apart,
and each reply turned one into the other, `(+ +mesh_rock (- k
+rock_job))`: they are one `(enums +part +ring_chunks ...)` in
`apps/demos/trench/jobs.inc`, its shafts and rocks `(erange)`s, a job's
number its mesh's.

So:

```lisp
(enums +rec 0
	(enum rung slot mass cell id dims kind state))
(elem-get rec +rec_dims)

;a set of kinds, its numbers never written, and another's after it
(enums +rung 0
	(enum leaf wall floor mass storey patch))
(enums +rung_city +rung_size
	(enum tree))
;the system's events, and an app's going on with the same set
(enums +event 0
	(enum close max min theme layout zoom_in zoom_out)
	(erange reserved 9))
(enums +event +event_size
	(enum play stop))
(bits +type 0
	(bit part ground whole))
(bits +type_city +type_size
	(bit tree leafy))
```

*	A library or the system owns the start of a set and an app extends
	it from its `+name_size`, Chris, 2026-12-21: an `enums` or `bits` that
	starts at its name's `_size` goes on with that set, `+name_size` its new
	end; anywhere else is "Enum redefined !". So an app's events are
	`(enums +event +event_size ...)`, none of them one of the system's:
	Magnifier, Stores, Storage and Keys had theirs from 0 over the
	system's, their own on 1 to 4, `+event_theme` and `+event_layout`
	among them, sent to every app.

*	A record's fields are read by `(enum-bind +name seq field ...)`,
	`lib/class/struct.inc`, not an `(elem-get rec +name_field)` each.
	A field written `(field pattern ...)` has its slot taken apart, as
	`(bind)` takes it: `(enum-bind +piece bit at turn (box lo hi))`.
	Its fields, their constants and the vars they are bound to are one
	name, Chris, 2026-12-21: "enums -> fields -> bind -> vars... all
	short names are the same", so a macro takes the name and puts it in
	each place. Order a record's fields so those used together sit
	together, from the front where most are read.

*	`(enum-bind)` writes the least work of three, as it expands, by costs
	measured on the M4: a read each, `(first)` `(second)` `(third)` or an
	`(elem-get)`, for one field of anything, or two or so of a record
	that is a symbol, never of an expression, which would be made each
	time; a `(bind)` of the record, `&` the gaps and `&ignore` after; a
	`(bind)` of a `(slice)` of five or more far in. A `(rest)` or a
	`(most)` is less than a `(slice)`, but a `&` or the `&ignore` is less
	than either. Measure such in a function with vars of its own: into an
	empty environment, as a `(times)` body's, `(bind)` takes its fast
	path, plain names and an `&ignore` alone, which a function's own
	seldom does, and a form made of quoted names looks each up as it
	runs, where one read from a file is bound (2026-12-22).
	Chris's point: a macro does what a compiler would, and each use has
	the best of it. Measure, then make the macro choose.

*	The `(enums)` of a record a method answers with go before the module's
	`(env-push)`, with those an app reads: inside it the app does not see
	them, and neither `check` nor the module's own tests say so, only the
	app as it loads. Run the app.

*	An `(enum-bind)` that names a record's last field may take a list of
	just that many and no more, as it has no `&ignore` then. A list that
	may be longer than its enum, a file's record that another kind goes
	on from, `+training` of `+roster` in `lib/nav/race_records.inc`, is read
	with a `(bind)` that ends in `&ignore`, or by fields before the last.
	Drive's training broke on its own file so, seen only as it was run
	on from one, never in the suite (2026-12-24).

*	A record that more than one app reads, sent or kept in a file, has
	its `(enums)` in a file of `lib/` they all import, not in the app that
	writes it: a race's in `lib/nav/race_records.inc`.

*	Where a record has no `enums` yet and is read by number, it gets one,
	where it is made, and those that read it are put on it; the physics'
	masks have `+collide_all`, every type, for a `-1`.

*	`(first)`, `(second)` and `(third)` give `:nil` past the end of a
	short list; `(elem-get)` and a short `(bind)` throw. A record built
	short, its later fields left off, read by name breaks: build each to
	the last field read, `:nil` where there is none. Trench's autopilot
	read a fighter's `(at ahead)` for its lead after the renaming, 2026-12-21.

*	`(bind)` returns the last value it bound, so not inside an `(and)`:
	a last field of `:nil` is false there.

*	A comparison or a `case` takes the names: `(>= (first rec)
	+rung_mass)`, `(case rung (+rung_mass ...) ((+rung_storey +rung_patch)
	...))`, a `case` key that starts with `+` being its value.

*	A set of kinds has its families as groups, `(group name line ...)`,
	nested, each a run that binds `+name_group_first` and
	`+name_group_last`, and a test of one is `(within val +name_group)` of
	`class/lisp/root.inc`, every file's, which expands to `(<= first val
	last)` with the two ends' numbers put in: Chris, 2026-12-21, "make the
	macro do the work". A member added or moved within a group moves its
	ends, and every test of it follows; none names a family's first and
	last member by hand. `(within val lo hi)` is for a run that is no
	group, two that overlap. A run of count slots, not each named, is
	`(erange field count)`, as `(struct name size)` is of a `structure`,
	count evaluated: `+name_field` its first, so `(+ +name_field n)` the
	nth, and `_first` and `_last` as a group's, for `(within)`. For the runs of an `enums`, whole numbers; a
	range of doubles is another thing.

	```lisp
	(enums +rung 0
		(group built
			(group small
				(enum leaf)
				(group section
					(enum wall floor)))
			(group whole
				(enum mass)
				(group opened
					(enum storey patch)))))
	(within rung +rung_small)	;(<= 0 rung 2)
	(within rung +rung_whole)	;(<= 3 rung 5)
	```

	The order wall, floor, leaf had `(or (= r +rung_wall) (= r
	+rung_floor) (>= r +rung_mass))`, and `(>= r +rung_mass)` for a whole
	took in the rungs an app added after it as well.

*	No field is called `size`: `+name_size` is the record's length, and
	a field of that name is the same symbol. Trench's rock's `size`,
	2026-12-21, was caught by the proof below before it ran; it is
	`radius`, what it is used as.

*	The names an `enums` or `bits` makes, every `+name_field` and
	`+name_size`, must be free in the boot environment, not only the ones
	written: `(enums +join ...)` of `gui/path/struct.inc` already binds
	`+join_size`. Each app loads in its own environment, so two apps'
	`+type` never meet.

*	A test of bits is `(bits? val +type_part +type_whole)`, true if any of
	them is set, its mask made one constant as it expands, never `(/= 0
	(logand val ...))` by hand; a mask given as a value is `(const
	(bit-mask +type_ground +type_whole))`.

*	A library's set an app adds to starts the app's from the library's
	`+name_size`, under a name of its own: a second `(enums +rung ...)`
	would bind `+rung_size` again and throws `Enum redefined !`.

*	Where VP shares them, the set is in the file both include, as
	`lib/wreck/consts.inc` is, and the VP names them as well, `(gotoif
	`(,rung < +rung_wall) 'fast)`.

*	A record read whole is unpacked by `bind`, above; a record read a
	field here and there, by its names. A bare `(elem-get f 12)` is a
	fault to fix where it is found, its record given its `enums`.

*	Proved the same by the same assembled code, a native's VP of the names
	byte for byte what it was of the numbers, and a run hashed before and
	after.

## DO NOT Shadow Built-in Function Names

Never use built-in function or primitive names as variable or argument identifiers.
Symbols such as `sym`, `str`, `num`, `char`, `type`, `list`, `first`, `rest`,
`last`, `find`, `slice`, `map`, `each`, `eval`, `read`, `print`, `length`,
`format`, `min`, `max`, `abs`, `sort`, `filter`, `path`, etc., are
core language primitives. Shadowing them breaks lexical/global lookups and
introduces subtle bugs. Always use descriptive names (e.g. `coin_sym`,
`item_name`, `val_str`).

What every task has with no import is `class/lisp/root.inc` and what it
imports, `lib/text/searching.inc` among them, so `found?` and the other
searching functions need none. A function not found by a grep of
`root.inc` for its `defun` may still be there: `(lambda-func? name)` or
`(func? name)` in a node is the answer, not a grep.

## Sensible Line Wrapping for `defq`, `setq`, and `bind`

Keep code readable within ~80-100 columns. Avoid both extreme vertical
ladders (one pair per line) and sprawling multi-variable lines:
```lisp
;; IDIOMATIC (sensible groupings by category, ~80-100 columns):
(defq *config* :nil +config_version 100
	*config_file* (cat (get :home *env*) "crypto.tre")
	*selected_symbol* "BTC" *coins_data* (list)
	*canvas_width* 360 *canvas_height* 110
	*btn_coin_0* :nil *btn_coin_1* :nil *btn_coin_2* :nil
	*btn_coin_3* :nil *btn_coin_4* :nil *btn_coin_5* :nil)

;; Wrap long list constructors across multiple lines:
(defq btns (list
	*btn_coin_0* *btn_coin_1* *btn_coin_2*
	*btn_coin_3* *btn_coin_4* *btn_coin_5*))
```

## Static `'()` vs Independent `(list)`

A `'()` is one list, made when the form is read, and the same list every time
that code runs: push to it and the next run starts with what was pushed.
`(list)` for one to change.

## Control Flow and Error Prevention

There is no `return` keyword;
a function yields the result of its last evaluated expression.
Non-local exits (`catch`, `throw`) work in every build, there is no build
without them, but they are for faults and debugging, not a way to steer
normal code. Code must prioritize input validation to prevent invalid
states from ever occurring, rather than catching errors after the fact.

## Conditionals & Branching (`if`, `ifn`, `when`, `unless`)

*	*`nor` and `nand`, Not `not` Round `or` and `and`:* `(nor a b)` is
	`(not (or a b))` and `(nand a b)` is `(not (and a b))`, each one form,
	macros of `class/lisp/root.inc` to one `cond` or `condn`: `(cond (a
	:nil) (b :nil) (:t))` and `(condn (a :t) (b :t) (:nil :nil))`. They
	stop at the first test that decides, as `or` and `and` do, and give
	only `:t` or `:nil`. `check` says so of a `(not (or ...))` or `(not
	(and ...))`. Chris, 2026-12-08: a convenient way of writing what is
	meant; natives were tried and measured, 2 ns, not worth the core.

*	*Implicit Progn on Else Clauses:* Both `(if tst then else_1 else_2 ...)` and
	`(ifn tst then else_1 else_2 ...)` treat the `then` branch as a single form,
	but treat all subsequent expressions in the `else` position as an **implicit `progn`**
	(evaluated sequentially via `:lisp :repl_progn`).

*	*NEVER Wrap Else Clauses in `(progn ...)`:*
	Wrapping the `else` clause in `(progn ...)` is completely redundant:
	```lisp
	;; ANTI-PATTERN: (if (not ...)) + redundant (progn ...) in the else clause:
	(if (not entry)
		(progn
			(defq md (Md))
			(def md :page_width page_w :zoom 1.0 :base_font_size 14)
			(. *right_container* :add_child md)
			(. md :populate_lines '("# Select an algorithm" "" "*No algorithm selected.*")))
		(progn
			(defq md_top (Md))
			(def md_top :page_width page_w :zoom 1.0 :base_font_size 14)
			(. *right_container* :add_child md_top)
			(. md_top :populate_lines (catalog-overview-markdown entry))
			...))
	```
	Instead, use `ifn` with the fallback in the single-form `then` branch, and let the entire main block flow into the `else` clause with zero `progn` wrapper:
	```lisp
	;; THE CHRYSALISP WAY: ifn + implicit progn in else clause + (def (defq ...)):
	(ifn entry
		(progn
			(def (defq md (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
			(. *right_container* :add_child md)
			(. md :populate_lines '("# Select an algorithm" "" "*No algorithm selected.*")))
		;; ELSE clause has implicit progn - no (progn ...) wrapper!
		(def (defq md_top (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
		(. *right_container* :add_child md_top)
		(. md_top :populate_lines (catalog-overview-markdown entry))
		(defq code_vdu (create-code-vdu (elem-get entry 7) page_w))
		(. *right_container* :add_child code_vdu)
		(when (defq idm (catalog-idioms-markdown entry))
			(def (defq lbl_space (Label)) :min_height 8 :border 0)
			(. *right_container* :add_child lbl_space)
			(def (defq md_bot (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
			(. *right_container* :add_child md_bot)
			(. md_bot :populate_lines idm))
		(def (defq lbl_pad (Label)) :min_height 16 :border 0)
		(. *right_container* :add_child lbl_pad))
	```

*	*Test-Result Passthrough:* When no `else` clause is provided:

	*	`(if tst then)` returns `:nil` when `tst` evaluates to falsy.

	*	`(ifn tst then)` returns `tst` (the non-nil test result) when `tst`
		evaluates to truthy.

*	*Macro Architecture of `when` and `unless`:*

	*	Single-form `(when tst form)` expands directly to `(if tst form)`
		for zero-overhead evaluation.

	*	Multi-form `when` expands to `(ifn tst :nil body ...)`, routing the
		body through the else-clause implicit `progn`.

	*	`(unless tst body ...)` expands to `(if tst :nil body ...)` for both
		single- and multi-form bodies.

	*	Both `when` and `unless` strictly guarantee returning `:nil`
		whenever the body is not executed, completely avoiding the
		fallback overhead of intermediate `cond` or `condn` structures.

*	*Idiomatic Negative Conditionals (Never `(if (not ...))`):*
	Never write `(if (not cond) ...)`. Always use ChrysaLisp's native negative
	conditional forms:

	*	Use `(ifn cond then [else ...])` when branching on a falsy condition.

	*	Use `(unless cond body ...)` for single-branch side effects or guard clauses without an `else`.

*	*Short True Branch on Same Line (Else Flows Below):*
	A very common ChrysaLisp idiom is to place a short `then` branch of `if`/`ifn` on the same line as the test, with the `else` (implicit `progn`) block flowing below:
	```lisp
	(ifn (str? price_str) "$0.00"
		(ifn (defq dot (find "." price_str)) (cat "$" price_str ".00")
			(defq int_part (slice price_str 0 dot)
				frac_part (slice price_str (+ dot 1) -1))
			(if (eql int_part "0")
				(cat "$0." (slice (cat frac_part "0000") 0 4))
				(cat "$" int_part "." (slice (cat frac_part "00") 0 2)))))

	(if (starts-with "-" chg_str) (cat chg_str "%")
		(cat "+" chg_str "%"))
	```

*	*Don't Waste Statements When Return Values Can Be Used Directly:*
	In ChrysaLisp, binding and evaluation forms (`defq`, `setq`, `push`, etc.) evaluate directly to their resulting value. Never waste a separate binding statement immediately before a conditional check:
	```lisp
	;; ANTI-PATTERN (wasting statements):
	(defq dot (find "." price_str))
	(ifn dot ...)

	(defq resp (http-get url))
	(when resp ...)

	;; THE CHRYSALISP WAY (embed return value directly in condition):
	(ifn (defq dot (find "." price_str)) (cat "$" price_str ".00")
		...)

	(when (defq resp (http-get url))
		...)

	(when (defq stream (file-stream path))
		...)
	```

*	*Use Built-in `min` and `max` Primitives:*
	ChrysaLisp has built-in `(min num num ...)` and `(max num num ...)` primitives that accept variable arguments:
	```lisp
	;; ANTI-PATTERN (manual comparison branching):
	(each (#
		(if (< %0 min_val) (setq min_val %0))
		(if (> %0 max_val) (setq max_val %0)))
		flt_pts)

	;; THE CHRYSALISP WAY:
	(each (# (setq min_val (min min_val %0) max_val (max max_val %0))) flt_pts)
	```

*	*Single-Line `if` / `ifn` / `when` / `unless` for Simple Forms:*
	When a conditional has a short test and concise form, keep it on a **single line**:
	```lisp
	;; IDIOMATIC (single-line for simple guard/init):
	(ifn *config* (setq *config* (Emap)))
	(unless *syntax* (setq *syntax* (Syntax)))
	(if (nempty? line) (push lines line))

	;; ANTI-PATTERN (vertical sprawl for a trivial branch):
	(ifn *config*
		(setq *config* (Emap)))
	```

## Lists as LIFO Stacks & The Rocinante Collector Pattern

*	`(push list elem ...)` appends to the end of `list` **and returns the list** as its return value!

*	*Avoid Imperative `(each ... (push l ...))` Accumulation:*
	Never pre-allocate an empty list and use an imperative loop to populate it:
	```lisp
	;; ANTI-PATTERN (redundant variables and environment lookups):
	(defq results (list) items '((1 2) (3 4)))
	(each (lambda ((a b)) (push results (calc a b))) items)
	```
	Instead, use the Rocinante collector pattern with `reduce`:
	```lisp
	;; THE ROCINANTE WAY (zero temp bindings, direct pipeline expression):
	(reduce (lambda (p (a b)) (push p (calc a b))) '((1 2) (3 4)) (list))
	```
	Because `(push p ...)` returns `p` directly, the accumulator flows seamlessly through each iteration of `reduce` with no intermediate variables, returning the completed list as the expression's value.

*	*Variadic `push` (Multiple Values in One Statement):*
	`push` accepts multiple elements: `(push list elem0 elem1 ...)`.
	Never write consecutive `(push l a) (push l b)` statements; write `(push l a b)`.
	In `reduce` collectors, you can push multiple items into the accumulator in a single step:
	`(push p item1 item2)`.

*	`(pop list)` removes and returns the final element.

*	`(first list)` is `(elem-get list 0)`.

*	`(last list)` is `(elem-get list -2)`.

*	`(slice list 1 -2)` returns the list minus first and last items.

## One Name for One Thing, in Every Record

A field, a property, a method, a key of a call: what is the same thing has
the same name in every library and app, Chris, 2026-12-24, "we need a
consolidated naming scheme in these libs". The names are those most of the
tree had already:

*	`at`, where it is; `mid`, the middle of its box or of its mass, where
	it has one of its own; `place` is a function's or a method's arg, or
	its getter, `(. mover :place id)`, never a new record's field.
*	`vel`, its velocity, never `drift` or `velocity`: `(. physics :add
	... :vel v)`, `(. mover :vel id)`. `speed` is a number, how fast, and
	`way` a direction of length 1.
*	`turn`, which way it is turned, a quaternion or a frame; `spin`, how
	fast it turns about each way, a vector, the Mover's with its turn after
	it, `+whirl`; `axis` and `rate`, the same as a way and a number.
*	`born`, when it began.
*	`kind`, which of an app's own kinds; `type`, its bits of a `(bits
	+type)`, what the physics meets by.
*	`colour` in a record of ours; `color` only where the GUI or a file's
	format has it so.

Before a new `(enums)`, look at what its like is called in the library it
is given to, and that its prefix is free: `+rock_size`, a message's, and
`+buoy_size`, how big a buoy is, were there before a record of either.

`check` does not see a name taken twice in files that meet only in an app:
`+known` was the shader compiler's and Water's too, and only running the app
said so, `Enum redefined !`. So `git grep '(enums +name'` over the whole tree
before a new one, and a field is never `size`, that is the count `(enums)`
makes itself.

## Pragmatic Lambda Usage (`#` vs `lambda`)

*	Use `(# ...)` for compact, performance-critical callbacks. Positional
	symbols `%0`, `%1`, etc., are globally interned with permanent
	`str_hashslot` cache indices.

*	A `(# ...)` is no faster than a `(lambda (k v) ...)` whose names are
	its own, 22 ns a call each, `(const f)` 10; but a name that is also a
	local of the function round it, in another place there, has its
	`str_hashslot` moved to and fro, and each is looked for again: 73 ns
	against 62 with `x` and `y` 20 names down, measured 2026-12-24. So `(#)`
	for a short quick one, above all where its names would be the
	function's round it.

*	One that wants only the second of two is `(lambda (k v) ...)`, never a
	`(#)` with only `%1`, which takes one arg, its first. Having `(#)` put a
	`&` for each `%n` not in it was thought of, 2026-12-24, and is not
	done: `%1` would be bound first, in slot 0, and looked for again by
	every `(#)` with a `%0`, and a `&` is not bound by the fast way, 29 ns
	where `(lambda (k v) ...)` is 24.

*	Use `(lambda ...)` when destructuring arguments or when explicit
	naming clarifies complex logic.

*	A lambda that only gives a function its args, each in order, is that
	function: `(map! (const !) '() 0 n)`, not `(map! (# (!)) '() 0 n)`;
	`(map (const +) as bs)`, not `(map (# (+ %0 %1)) as bs)`; a local
	holding a function given as itself, `f`. The wrapper is a call more for
	each element, 2 to 2.6 times as long, measured 2026-11-24, and it
	narrows the function: `(# (+ %0 %1))` is a `+` of two, where `+`, as
	most of the system's functions, takes any number, so `(const +)` walks
	as many sequences as it is given.

	So a function that takes any number, `print`, `prin`, `str`, `cat`,
	`list`, `+`, or exactly the number the caller gives, an iterator one an
	element of each sequence, `reduce` two, a callback what it is called
	with, needs no wrapper at all: `(each (const print) lines)`, `(map
	(const str) nums)`, `(reduce (const push) forms todo)`, and `(map
	(const list) as bs)`, the zip, as many sequences as it is given (Chris,
	2026-12-12). A `(#)` takes exactly the `%n` it names, so where one works
	its caller gives that many, and the function itself is given the same;
	`(lambda (x) (str x))` is the same wrapper written longhand.

	Not of a macro, `inc` or `not`, nor a special form, `if`: they are no
	function to give. Nor of a function defined later than where the
	wrapper is made: `(def *board* :on_pens (# (pens-shown)))` as an app
	loads looks `pens-shown` up when it is called, a bare `pens-shown`
	there and then, before it is defined. `check` says it of a function of
	the system only, of `(# (f %0 ... %n))`, `(# (f))` and `(lambda (a b)
	(f a b))`, each arg given in order and no more. A wrapper that gives
	fewer than it is given, `(lambda (k v) (print k))`, it leaves: whether
	the function takes the rest, a native of optional args say, is not to
	be told from the source.

*	**NEVER** use `(bind ...)` inside an anaphoric `#` lambda
	(anti-pattern: `(# (bind '(k v) %0) ...)`). Doing so introduces
	local symbols that destroy the cache benefits of `%0` while adding
	`bind` overhead. Use `(lambda ((k v)) ...)` instead.

## Variable Binding and Shadowing

*	Do not nest `let` or `let*`. Use `defq` to declare and bind multiple
	variables simultaneously in scope:

	(defq a 1 b 2 c (list))

*	Never use built-in function names as variables (e.g. `path`, `str`).
	Variables, functions, and macros share a single symbol environment.

*	Use `bind` for destructuring sequences and return tuples:

	(bind '(w h) (. view :get_size))
	(bind '(x y &rest tail) my_list)
	(bind '(x y &ignore) my_list)
	(bind '((x0 x1 &ignore) (y0 y1 &ignore) &ignore) nested_list)

	Note: `&` is a 1-to-1 placeholder skipping a single element. `&ignore` terminates binding immediately and ignores all remaining trailing elements.

*	**`bind` Semantics (`(def (env) ...)` vs `(set (env) ...)`):**
	`(bind '(var1 var2 ...) seq)` directly inserts new bindings into the current local environment `(env)`. It performs `(def (env) ...)`, **NOT** `(set (env) ...)`.
	Because it defines variables in the local frame, `bind` does **not** update or mutate existing outer bindings or global variables (`*...*`).
	To update pre-existing outer or global variables, always use `setq`:
	```lisp
	(setq *selected_id* (. *config* :find :selected_id)
		*selected_cat* (. *config* :find :selected_cat)
		*search_query* (. *config* :find :search_query))
	```

*	**Extracting Map Values with `gather`:**
	To extract multiple values from a map or tree in a single call, use `(gather map :key1 :key2 ...)`. It returns a list of the resolved values:
	```lisp
	;; Extract multiple values from a map directly into local bindings:
	(bind '(x y width height) (gather *config* :x :y :width :height))
	(bind '(sx sy buffer) (gather meta :sx :sy :buffer))
	```
	This eliminates repetitive individual `(. map :find :key)` calls when populating local variables.
	It asks the map `:find`, so it is for an `Fmap`, `Emap` or tree, not an
	object of a `defclass`, whose vtable has no `:find`: there it stops with
	`(. env sym [...]) symbol_not_bound` of `:find`. Read an object's fields
	by `(get :key this)`.

## Object Syntax & Sensible Wrapping

*	Method call: `(. obj :method arg1 arg2)`.

*	Chained method call returning `this`: `.->` macro:

	(.-> *canvas* (:set_color +argb_black) (:fill 0))

	A run of calls on one object whose methods give it back is always a
	chain, never `(. obj ...)` line after line: the object is read once,
	where each `(. obj ...)` looks it up again, and the run reads as the one
	thing it does. Several lines are one method a line, a tab in:

	(.-> render
		(:mesh +mesh_sky (sky-verts) (first sky_files))
		(:mesh +mesh_glow (glow-verts) (first +glow_files)))

	A `setq` between two of the calls that needs neither is moved out of
	the run. Flight, Armour, Trench, Space and Drive had their meshes so,
	one `(. render :mesh ...)` a line, till 2026-12-21.

*	Property access: `(get :prop obj)`.

*	Property create or mutate: `(def obj :prop val)`.

*	Property mutate only: `(set obj :prop val)`.

*	**Sensible Wrapping for `(def)` and `(set)`:**
	Avoid the vertical ladder anti-pattern where every single property and value occupies its own indented line. Instead, flow property pairs sensibly across lines, grouping 2 to 3 related pairs per line within ~80–100 columns, or keep the form inline on a single line if compact:
	```lisp
	;; ANTI-PATTERN: Excessive vertical sprawl (1 pair per line):
	(def (defq vdu (Vdu))
		:font +font_code
		:vdu_width 80
		:vdu_height h
		:paper 0
		:ink +argb_black)

	;; IDIOMATIC: Sensible wrapping (2-3 pairs per line, ~80-100 columns):
	(def (defq vdu (Vdu))
		:font +font_code :vdu_width 80 :vdu_height h
		:paper 0 :ink +argb_black)

	;; IDIOMATIC: Compact forms kept on a single line:
	(def (defq backdrop (Backdrop)) :paper +argb_grey1 :min_width (max pad_w page_w) :min_height rh)
	(def (defq scroll (Scroll +scroll_flag_horizontal)) :min_width page_w :min_height rh)
	```

## Anaphoric Loop Index `(!)`

In `each`, `each!`, `map`, `map!`, `every`, `some`, `some!` and `lines!`,
the form `(!)` evaluates to the current zero-based loop index, counted from
the start of the sequence, not from the start of a span given:

	(each (# (print "Item " (!) ": " %0)) my_list)

## Short Anaphoric Lambdas `(# ...)` vs `(lambda ...)`

Always use `(# ...)` when using positional arguments (`%0`, `%1`, etc.):

	(map (# (mat3x2-vec2-mul m %0 (cat %0))) paths)

NEVER write `(lambda (%0) ...)`. The `lambda` form is strictly reserved for
explicitly named parameter lists: `(lambda (item) ...)`.

## Compile-Time Constants

Force compile-time arithmetic or lookups
using `(const ...)`:

	(* x (const (/ 180.0 +fp_pi)))

A number written and made another kind there, `(n2d 60)`, is made each
time it runs, wherever it is, in a function or at the top of a file or a
test: Chris's rule of the whole tree, 2026-12-10. Where it is used once,
`(const (n2d 60))`, made as the file is read. Where it is used often, a
`+name` in a `defq`, for what it is, `+cruise (n2d 24)`, as far as it is
used: of the library where libraries use it, of the app where the app
does, of the file where only the file does; it is prebound into each
place it is used, the one instance, and nothing is made at run time.
Where `lib/consts/numbers.inc` has the number, use that, `+double_4`,
`+double_1/2`, `+float_2`, importing it, or give it a name of the file's
own bound to it, `(defq +missile_ahead +double_4)`, the same instance. A
number parsed each call, `(str-to-double "0.6")`, is the same. `(n2i 7)`
and `(n2q 2)` are `7` and `2.0`, written so; a test of the conversion
itself has `;check off` on its line. A file with many, a library above
all, is a module, its numbers its own, see Manual Scope Control. `check`
has `conv` for it, everywhere, and the same number in `(const)` 3 times
in a file it takes for one that wants a `+name`.

## Top-Level `defun` Definitions (Prebinder Rule)

**NEVER** nest `defun` inside another `defun`, `progn`, `catch`, or other expressions!
The ChrysaLisp prebinder scans top-level forms to discover functions, prebind symbols, assign frames, and optimize call sites.
If a `defun` is placed inside `(progn ...)`, `(catch ...)`, or another function, the prebinder cannot see it, causing `symbol_not_bound`, `wrong_num_of_args`, or compilation failure.
Always define all functions with `defun` at the top level of your file.

## GUI Application Event Loop Pattern

	(defun main ()
		(defq select (task-mboxes +select_size) *running* :t)
		; ... setup widgets / window ...
		(. *window* :open :here)
		(while *running*
			(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
			(cond
				((= idx +select_main)
					(if (= (getf msg +ev_msg_target_id) +event_close)
						(setq *running* :nil)
						(. *window* :event msg)))
				(:t (. *window* :event msg))))
		(. *window* :close))

## NEVER Run GUI Code from TUI or Test Environment

GUI classes (`View`, `Window`, `Vdu`, `Flow`, `Button`, `Label`, `Md`, etc.)
and desktop apps (`apps/desktop/`, etc.) require full system mode with the
GUI subsystem, compositor, and window manager (`./run.sh -f`). They are NOT
present in the headless test environment or the TUI boot image
(`./run_tui.sh`); attempting to reference or instantiate GUI classes from
test scripts or TUI causes immediate `symbol_not_bound` errors.

To run GUI dependent code from an agent, pipe a `lisp -r` snippet to
`./run.sh -n 1 -f`, which gives the GUI boot image with a TUI attached to
the host. A widget tree can be built this way and dumped with
`(ui-save stream view)` for inspection, or a live window opened for the
user to interact with, see the `chrysalisp-gui-apps` skill.

## Short-Circuiting, Embedded Binding, and Branching (`and` / `or`)

*	`and` expands to `condn` (testing for `:nil`), and `or` expands to
	`cond`. Write predicates for zero wasted interpreter evaluations.

*	*Embed `defq` Inside Consumer Predicates:* Do not write standalone
	`(defq ...)` clauses in an `and` chain. Bind variables directly
	inside the comparison that uses them:

	(eql (third %1) (defq d (third %0)))

*	*Order Clauses for Fastest Failure:* Place the most discriminative
	test earliest to lazily abort execution before further bindings.

*	*Leverage `cond` Branch Conditions:* Put `(and ...)` directly as
	the `cond` branch condition; do not wrap the body in `(when ...)`.

*	*Use `when` Naturally for Multi-Statement Blocks:* Inside `case` or
	unconditional blocks, use `(when tst a1 a2)` directly.

*	*Anti-Pattern:*

	(cond
		((eql op0 'cpy-rr)
			(when (and (defq cpy_info (pfind +map (first %1)))
					(defq d (third %0))
					(eql (third %1) d)
					(defq s (second %0))
					(nql s d))
				(case (first cpy_info)
					(:cr
						(elem-set emit_list (!) (list (second cpy_info) (second %1) s d))
						(elem-set emit_list (inc (!)) '(nop)))))))

*	*Correct Pattern:*

	(cond
		((and (eql op0 'cpy-rr)
				(defq cpy_info (pfind +map (first %1)))
				(eql (third %1) (defq d (third %0)))
				(nql d :rsp)
				(nql (defq s (second %0)) d)
				(nql s :rsp))
			(case (first cpy_info)
				(:cr
					(elem-set emit_list (!) (list (second cpy_info) (second %1) s d))
					(elem-set emit_list (inc (!)) '(nop))))))

## Spans and Parts of Sequences (`each!` and Friends, No `range`)

The `!` iterators take their sequences as a list, and a start and end:
`(each! f seqs [start end])`, `(map! f seqs [start end out])`,
`(filter! f seq [start end out])`, `(reduce! f seqs init [start end])`,
`(some! f seqs [mode start end])`. `docs/ai_digest/rocinante.md` is their
doc.

*	Part of a sequence, or backwards, is a start and end, never a `slice`,
	`rest`, `most` or reversed copy made only to walk. A start past the end
	walks down. `(!)` is the index in what is walked, not counted from the
	start given. Keep a `slice` where the copy itself is wanted.

*	Two sequences side by side go in the one list, `(each (lambda (a b) ...)
	as bs)`, never `(elem-get bs (!))` inside a walk of `as`. `check` flags
	that.

*	Results of several walks collect into one `out` list of `map!` or
	`filter!`, not a `cat` of several. A walk that stops early is `some!`,
	whose mode comes before its span: `:nil` stops at the first that is
	not `:nil`, `:t` at the first that is, as `every`. A span of numbers is
	`(some! f '() :nil a b)`; `(some! f '() a b)` takes `a` as the mode.

*	There is no `range`. A span of numbers is an iterator with an empty
	list of sequences, `(each! (lambda () ... (!) ...) '() start end)`: the
	lambda takes nothing, `(!)` is the number, the end is not done, a start
	past the end counts down, an end not given is 0. `(map! (const !) '() a
	b)` is a list of the numbers where a list is the thing wanted. A count
	is `(times n ...)` or `(for start end ...)`. A step is a count of steps
	and `(* (!) step)`. `test-output` code can hold no `!`, so a span there
	is a `while`.

*	Bytes or text built a piece at a time go into a `(string-stream
	(str-alloc size))`, written in place, then `(str out)`, not a list of
	parts and `(apply cat ...)`.

*	An expression of only constants and literals inside a function is
	`(const ...)`. A value used once is put where it is used, not named.

*	A function that ignores what it is given is `(lambda (&ignore) ...)`,
	of any number of arguments, none among them. `&` skips one place before
	names that bind, `(bind '(& b c) seq)`, `(lambda (& y) ...)`, and takes
	exactly one there. Never `(lambda (_) ...)`, which binds a variable
	named `_`. `&` is the wildcard of `lmatch?`'s pattern too, `(lmatch?
	inst '(cpy-rr & :r1))`. A `_` that is read, a macro's body spliced
	as `~_`, is a name and stays. The error a `catch` hands its handler is
	`%0` to `%7`, not `_`.
	`(const identity)` passes its argument on.

## No Recursion, a `(list)` Is the Stack

No function calls itself, or a ring of others. The stack runs out, and
each call shadows the hash slots of its names. A tree is walked with a
`(list)` of work items, popped and pushed, as `flatten` in `root.inc`
does. A code generator lays the tree out as a flat list of steps first,
then runs over the steps with a value stack.

## Characters Are Literals

A character known when the file is written is a string literal: `"\n"`
`"\t"` `"\r"` `"\v"` `"\f"` `"\b"` `"\q"` (a double quote) `"\\"`, the
character itself, or `"\xNN"`. Never `(ascii-char 10)` or `(ascii-char
+char_lf)`. The `+char_` names are the codes, for comparing and key codes.
`check` has a `char` rule for it.

## Time with `time-it`, Never by Hand

Every measurement uses the macros of `class/lisp/root.inc`: `(time-it
heading body)` prints the time of the body and nests; `(time-add heading
body)` adds the time to a total, and `(time-report)` prints the totals,
counts and longest, for what runs too often to print. A repeat count goes
inside the body, `(times n ...)`. Never write `pii-time` loops, best of N
or sums by hand: a missing feature is added to those macros, in that one
place.

Where a function can be written several ways with the iterators, time the
variants and keep the fastest. A session carries an offset of its own of
up to about 20 per cent, so compare variants across several fresh
sessions, interleaved, against the old code's own spread.

## Traps

`docs/ai_digest/lisp_traps.md` is the list of known traps, each pinned by
`tests/class/lisp/root_traps.lisp`. Read it before writing new Lisp, and add a
new trap there with its test. Others to know:

*	`(ifn tst then else ...)` runs then when tst is `:nil`: a cache made
	in then and kept in the else, `(ifn (get :k e) (defq v (make)) (def e
	:k v) v)`, is made every time and never kept. Write `(unless (get :k e)
	(def e :k (make)))` then `(get :k e)`. SQLite's unique key sets so,
	28 ms an insert till 2026-12-09.

*	`(elem-set seq i v)` gives back the sequence, not v: compare the value
	itself, `(elem-set stills i (defq st ...))` then `st`, never what
	`elem-set` gave (2026-12-08, a stand-still count compared as a list).

*	`print` from a `lisp -r` script, or a long run's task, is held in a
	buffer and comes out in lumps or at the end: a progress line meant to
	be watched is followed by `(stream-flush (io-stream 'stdout))`, as
	`tests/suite.inc`'s `(test-say)` does.

*	A child of `jobs-farm` idle past its timeout goes and tells the farm,
	a reply of only the reply header, `+job_reply_size` bytes, its key the
	job's with `+job_going` set. An on_reply that reads an answer from
	every reply fails on it: one that short goes straight to `(. herd
	:answered msg)`. It only shows once a step outlasts a child's idle
	time, when some children finish early (Drive's trainer, 2026-12-07).

*	A `+name` is put in the code by value. A list made by a call, `(cat
	...)` or `(list ...)`, is then run as a form: store it `(list quote
	...)` or give it a `*name*`. `(const (list ...))` is the same. A
	`+name` used in the `defq` that makes it is not yet the constant; use
	it in a later `defq`. `check` has `early`.

*	A `+name` of your own that some import already binds, `+tri_size` of
	`lib/math/scene.inc`, is that one's value where you write it, even as
	the key of your own `defq`, `(defq 4 ...)`, not_a_symbol. Name it for
	its file, `+triangle_size`.

*	Lisp has no `(return)`: the shader language does, Lisp does not, and
	neither `check` nor `forward` says so, it is an unbound symbol when
	run. A function that would leave early is two, one a dispatch:
	`(if (stopped? x) (stand x) (move x))`.

*	`(def obj :k v ...)` gives the last value it set, not obj. Name what
	is made, `(def (defq node (Scene-node)) :spin s)`, then use `node`:
	passed straight on, `(. parent :add_node (def (Scene-node) ...))`, or
	given back by a maker, the value goes where the object was meant to.
	`check` has `(. (def ...) :method)`, not an argument or a result.

*	A function given as a value, a callback or an entry of data, is looked
	up when used unless written `(const f)`, and defined above. A local
	bound to a lambda, `(defq f (lambda ...))` then `(f ...)`, is a lookup
	at every call: make it a real function defined above its caller.

*	`>>` is the logical shift, `>>>` the arithmetic one. A shift of a value
	that can be negative wants `>>>`.

*	`(# ...)` takes exactly the `%n` it names: with only `%1` it takes one
	argument, not two. Use a `lambda` for the second of two.

*	`list?` is true of anything made of a list, an env, an `Fmap`, an
	`Fset`, a `pset`, and gives the type depth. `list??` is a plain list.
	So `(length)` of an `Fmap` or `Fset` is its number of buckets, whatever
	it holds: how many it holds is `(. map :size)`.
	`(str? :nil)` is true, a symbol is a string: `str??` for a string.

*	`(find x lists)` finds only the same object: match by contents with
	`some` and `eql`. `eql` of two lists compares big numbers as objects,
	so compare lists of keys with `(every (const =) a b)`. `eql` of two
	vectors compares their elements, it is not identity.

*	`(found? text substr)` tests for a substring, `find` takes one element.
	`(rfind x seq)` is the index just past the match. `(str-to-num
	"word")` is 0, not an error.

*	`(apply (const pset) lst)` makes `lst` itself the pset, give it `(cat
	lst)`. `(pfind pset key)` asks if a key is in a pset.

*	**Pairs found by a key are a `pmap`**, never a list walked by `(some (#
	(if (eql (first %0) key) %0)) pairs)`: `(pfind m key)`, `(pinsert m key
	val)`, `(perase m key)`, all in place, its pairs in the order put in by
	`(partition m 2)`. The key may be a symbol, a string, a number or a
	list, and a table written out is `(defq +name (pmap key val ...))`. Of
	eight the last is found in 17 ns, by the walk in 266. It stays a list
	where the place in it matters, a key may be there twice, `:nil` is a
	value to be told from none, or the test is not equality. With many
	keys that come and go, an `Fmap`.

*	**One out of a list, the order not kept,** is `(elem-erase array idx)`,
	in place, the last put where it was; `(erase)` keeps the order and is a
	copy. One line of a file by its number is `(lines! identity stream n
	(inc n))`, `:nil` past the end.

*	`()` given to a function is run: write `(list)` or `'()`. `&ignore` ends
	a pattern, nested ones too, so name every part before it.

*	A value held in no name is let go of at once: hold an object whose
	letting go does something, `(defq stdio (create-stdio))`.

*	`(exec form)` and `(macrobind)` rewrite the form in place; `(exec (copy
	form))` keeps the text to send on. The expand and prebind steps never
	go inside a `quote` or `quasi-quote`, so a lambda made by `eval` of one
	is neither: a macro in it gives its expansion back as a list when
	called, `(* 2 3)` not 6. `(exec form)` is `(eval (macrobind form))`,
	so make such a lambda by `exec`, not `eval`. A quoted form written in
	the code is expanded and prebound as it is read by `static-q` and
	`static-qq`, and prebound only by `static-qqp`.

*	A macro of a library imported in the same top level form is not a
	macro yet when the form is made, and gives its expansion back as a
	list, silently. In a task's text put the import a form apart.

*	A module's own `defq` globals are gone once it pops: a function of it
	that names one at run time fails. What is prebound is not named at run
	time: a `+name`, and a function defined before the one that calls it,
	are put into the code as it is made, the one instance, so they may stay
	the module's own. What is looked up as it runs must be exported: its
	state, a function called before it is defined (`forward` lists them;
	move it up instead), and a `defclass`'s `*class_Name*`, by
	`(export-classes '(Name ...))`, or its constructor fails. What its
	importers share with it, a `structure` and its `_t` names, an `enums`,
	goes above the `(env-push)`, not into the export. A module can not have
	a `+name` its importer has already: the name is read as its value, and
	its `(defq)` fails `not_a_symbol`; use the importer's. So a library's
	module, imported anywhere, names its own with its prefix,
	`+mp3_pcm_scale`, never a bare `+pcm_scale` an app may have, and so
	its functions, `view-matrix` of `lib/math/view.inc`. A library the GUI
	service has in the node's root, `service/gui/shared.inc`, is seen by
	every app: one that defines a name of it does not load, `Function
	override !`, and `check` says so. A sensible library
	name stays and the app's is changed; one with no prefix is changed. The
	library's numbers, `+double_1`, `+double_1/4`, `+float_2`, `+double_pi`,
	are `lib/consts/numbers.inc`: a file that names one imports that, or
	`lib/math/vector.inc`, which does, else it runs only where something
	else happened to. A module run
	inside an app, calling the app's own functions, is given the app as its
	context in `check`'s `+unbound_context`.

*	There is no build without the checks: the normal build,
	`*build_validate*` `:nil`, checks the arguments of every binding, and a
	validate build, `:t`, adds more, `root.inc`. So a wrong argument is always an error, and the
	check is on the hot path of every call: make it the dispatch, the
	`vp-assembler.md` walk back along the classes. Run a new stream or
	service on the `-e` emulator.

*	`(print ...)` is buffered: a second `(print)` flushes it to the host.
	`stream-flush` of a `string-stream` sends it to stdout; capture what a
	writer writes with a `lisp-stream`.

*	A structure's name is its fields' prefix: name an app's structures for
	the app, `+pcb_job`, or two files clash.

*	`(reduce f seq :nil)` is `(reduce f seq)`: a start of `:nil` is no
	start, the first element is, and an empty seq is an error,
	`not_valid_index`. A search for the last that fits, `:nil` if none, is
	a walk that keeps it, `(each (# (if (fits %0) (setq found %0))) seq)`,
	or `reduce!` given its `:nil` and span. The Jukebox's seek met it with
	no order starts known yet.

*	A mailbox at the head of a mail is bytes, `+net_id_size` of them, any
	of which can be a newline or a space. A separator of the text after it
	is found from there, `(find "\n" msg +net_id_size)`: the Jukebox's
	measure child found the first of all, and a window whose mailbox had a
	newline in it never had a song's length.

*	`>>` is a logical shift, `>>>` the arithmetic one: `(>> -100 2)` is a
	number near 2^62, `(>>> -100 2)` is -25. A port of C's `x >> n` of a
	signed value is `>>>`. And `/` rounds toward 0, `(/ -7 2)` is -3, as C.

*	`(str-alloc n)` is not cleared, it holds what the memory last had: a
	run of zero bytes is `(pad "" n "\x00")`.

*	An array of numbers crosses a stream whole, never a number at a time:
	`(write-nums stream array)` and `(read-nums stream bytes array)`,
	`lib/streams/nums.inc`. Each number read by `read-long` and pushed is
	boxed, 25 to 50 times slower. The parts they are made of: `(obj-set
	(str-alloc n) +str_data n array)` is an array's elements as a str,
	`obj-set` takes an array of numbers or a raw array as its value, and
	`(push array str)` takes a str's bytes as elements, as it does those
	of any array of numbers or raw array, of any width, `(push (floats)
	(ints ...))`. A list pushed into one is an error. `obj-get` and `obj-set` of an
	array itself reach its own cell, its header, not its elements.

*	An env kept in one of its own variables, `(defq *e* (env))`, is a
	circle: it is never let go of and its task does not end, a `lisp`
	script hangs at its last line. Keep `(weak-ref (env))` and `(obj-ref)`
	it when it is wanted, `lib/motion/iframe.inc`.

*	`(stream-seek stream offset whence)` gives the new place, a number,
	not the stream: seek it as a step of its own, then read it.

*	`get-short`, `get-int` and the other typed getters read memory at its
	natural alignment, the VM's rule: a field of a file is at any place,
	read it by `(code str width idx)` or `(code-be)`, signed by
	`(sign-extend v bits)`. `get-byte` is a signed byte anywhere. The high
	byte first is native at every level, 2026-12-10: `(code-be)` and
	`(char-be)` beside `(code)` and `(char)`, `(read-char-be)` and
	`(write-char-be)` beside the stream's, with `read-uint-be` and the
	rest over them, and the `+type_*_be` fields of `(obj-get)`,
	`(obj-set)`, `(buf-get)` and `(buf-set)`, at any place, which
	`get-short-be`, `set-int-be`, `get-double-be` and their like are.
	`(code-be)` refuses a read past the end of its str; a `get-*-be` is
	bound, as a `get-*` is, by the heap cell the str is in, so of a file's
	bytes, which may be cut short, `(code-be)` is the reader, and the
	faster. A reader does not write its own. A native given a
	file's bytes is held to the same: its 16 bits are two loads of a
	byte, as `media_widen` of `lib/media/lisp_tracker.vp` has them, and
	`./run_tui.sh -V` says each load that is not at its alignment.

*	`(sort list)` and `(sort list (const cmp))` of strs and syms, and
	`(sort list (const -))` of numbers all of one class, are compared by
	the native sort itself, no call made; a lambda that does the same,
	`(# (- %0 %1))`, is applied every compare, 9 ms to 1 for 20000. Give
	the function itself where it will do, and a lambda only for another
	order, a key or a mix of kinds.

*	`(lines! fn stream)` stops at the first line `fn` gives other than
	`:nil` for: end the lambda `:nil` to read them all.

*	An IT plays with `(random)`, its instruments' random volume and pan
	and the random waves: two renders of one are not the same. To compare
	players by what they play, `(redefun random (n) ...)` a fixed sequence
	before the players are imported, and start it again for each song.

*	A tracker's voices are the mixer's, `+mix_size` numbers each, and a
	stepped player (IT, MED) gives each its filter, `:fa0 :fb0 :fb1`, 0
	none: a channel without them gave the mixer `:nil`, a pointer, and a
	MED played clipped flat out.

## Use What Is There, and Grow the Tools

*	Before a new part, a watcher, a registry, a check, a tool, ask what
	already does it: service names and their scopes, mail, `open-task`,
	`open-child`, `node-spawn`, and the commands of `cmd/`. Grep `cmd/` and
	these skills first, and offer the small version.

*	A library facility is written once. Where a library or an app carries
	its own copy of what a library does, or two libraries do one job, merge
	them. It is not a drive to cut lines: alike frame code in apps is fine.
	A library many tasks import may be proposed for `root.inc`, measured
	first; files keep their `(import)` lines. Check `includes` and
	`imports` after.

*	Work on the tree is done by the tree's own commands, `files`, `grep`,
	`check`, `forward`, `brackets`, `lint`, `imports`, `tests`, not host
	shell or Python scripts. A host script used twice is a candidate for
	`cmd/`.

*	Run `check` on new or changed Lisp before its first run. It reads paths
	from stdin, one folder or file at a time: `files <folder> | check`,
	or the paths of files and folders as its arguments, any number:
	`check lib/physics/ tests/apps/demos/space/field.lisp`. `files` takes one
	path and an ending, so `files a/ b/` lists a/ ending in b/, nothing.
	Read all of what check says, never through a `tail`: a finding is a
	line among the others, and a cut hides it. `check`, `forward` and
	`brackets` need the Lock service and say nothing without it: a
	`run_tui.sh -s` script starts it first.

*	A strange error after an edit, a `symbol_not_bound` of an assembler
	name, a form run at the top level, is first a `brackets <file>`, which
	gives the line and column of a stray or missing bracket.

*	A fault the source text alone would have shown gets a rule in
	`cmd/check.lisp` in the same change as its fix, with a case in
	`tests/lib/text/tree.lisp`. Only what is decidable from the text, and
	tried on the tree first. A line that does it on purpose carries `;check
	off`.

## Ownership Is a Tree, Back Links Are Weak

Letting go of the last reference to a structure, a window, a board, a
farm, frees all of it, with no release call to remember. A link back
towards an owner is a `(weak-ref owner)`, claimed with `obj-ref` only while
it is used, on a path that came through the owner. A `:close` of a farm or
jobs is a courtesy to the children; if memory ever needs it, that is a
logic bug. `(view-loops view)` finds cycles, and `tests -e` fails a module
that leaves its node holding more.

## Mail Is Unordered, Mailboxes Are Cheap

*	Two messages between the same two tasks can arrive in either order
	where there is more than one route. That is by design. What needs order
	uses the `:in` and `:out` streams, or waits for one step before sending
	the next.

*	Late or stale replies are not filtered with flags or counters. Make a
	new mailbox, `(mail-mbox)`, put it where the old one was, the select
	list or `(. jobs :reply_to mbox)`, and let the old one go: mail to it
	goes nowhere.

*	A task sent more than it need do, each seek of a drag, each search as
	it is typed, does only the last: what is asked is kept as it is read,
	and done once `(mail-waiting? mbox)`, `sys/lisp.inc`, says none is
	waiting. Long work looks at it too, and leaves off for what is newer.
	Not `(mail-poll (list mbox))` written out.

*	A str sent is the receiver's. Mail to a task on the same node is not
	copied, what arrives is the str that was sent, so the sender does not
	write into it after. One made for the send, `(str-alloc)` and `setf->`,
	needs nothing more. One kept to be sent again, a job a farm may give
	out twice, is sent as a fresh `(cat msg)` each time, and the one kept
	is never sent. `Jobs :give` wrote the key of
	the next child into a job it had already mailed, a child on the farm's
	node still at work on it read the new key, and its answer was taken for
	another job's. Only a child on the one node can see it, so a farm of
	many nodes seldom shows it and one of few does.

## Messages Drive, Inactivity Dissolves

Read this before designing anything two tasks do together, an app and its
child, a farm, a service and its clients. The full rule is in the
`chrysalisp-net-testing` skill, "Rules Of Distributed Code". In one line:
assume the other is there and can be reached, and never depend on it. It
is always best intentions, with a fall back. A far task is not launched
till its launch reply comes, and may never be; a job sent to it then may
not arrive; an answer may not come back.

*	Messages drive the states of an application, and fast: a job, its
	answer, the next. That is the ideal path, and all of the usual one.

*	Acks, stops and exits are courtesies, sent to make a change quick: the
	app's empty message that ends a child at once, a child's word that it
	is going. Nothing may depend on one arriving.

*	No side can know the other is there, so no protocol tries to make it
	certain. Inactivity dissolves what is left: a child given nothing for
	its idle time takes its parent to have gone and goes; a parent with
	work out and no answer for its patience takes the child to have gone
	and starts again. Every task has such a time, none blocks on a mail
	read for ever.

*	A start is a message too: `open-task` with a mailbox of the select
	list for the word that it started, never `open-child` or
	`open-remote` where the node may not be there to answer, they wait
	for ever, and in an app with the window frozen. What is for the task
	is kept till it says it has started.

*	Never keep track of whether a child may have gone. A farm lasts only
	while its work goes on: when the work stops, or what is out is no
	longer wanted, let it go, the courtesy that ends its children at once,
	and when work starts again make a new farm with new mailboxes. `(setq
	jobs (jobs-end jobs select +select_task +select_reply))`,
	`lib/task/jobs.inc`, is the letting go, and every app with a farm
	uses it. Chess does it for each game, Digits for each run, Surface at
	each change of mode, Mandelbrot and Mesh when the picture has stood
	still a few seconds, less than the 5 a child waits for work. No
	`:restart`, and no time kept to guess by whether they went.

*	A farm open with nothing to do dissolves too: each child goes at its
	idle time and says so, and none is started in its place till there is
	a job for it, `lib/task/jobs.inc`. Two faults it had, 2026-12-19: a
	child that had never had a job could not say it went, as it knew its
	farm only by a job, so Armour's shots, the first past what one child
	could do in half a minute, went to seven long gone and waited out 30
	s each; now it is told whose it is as it comes up, `+job_hello`. And
	each that went was started again with no work for it, for as long as
	the farm was open. No child has a loop of its own: a farm's is in
	`(job-child)`, one of every node in `(node-child)`, any other in
	`(child-loop)`, `lib/task/child.inc`.

*	One model for work that the CPU or the GPU may do: a farm either way,
	of many children for the CPU, of one for the GPU, the same job and
	the same answer, each child writing shared memory, a `:pixmap` or a
	`:buf` by its key. One farm at a time, the other's let go of at the
	switch. `lib/gpu/tile.inc` and `lib/gpu/shade.inc` are the two sides
	for a pixel shader; Surface, Raymarch and Mandelbrot are made so.
	`docs/ai_digest/render_farm.md` is the whole of it, with a skeleton
	of an app and of a child: read it before writing either.

*	An answer drives the next job. An app that gives a frame only on a
	tick of its timer draws every other tick when a frame takes a little
	over one: give the next on the answer when the last took a tick or
	more, and leave a faster child to the timer.

*	Long work is a child's job, not a slice of the app's loop. An app that
	does a part of something in each frame, so many ms of it, to keep its
	loop free (Motion's dry run and seek, Molecule's build) is to give it
	to a child as a farmed job instead, the child calling `(task-slice)`
	as it goes, its answer the result (Chris, 2026-11-21). What the child
	makes that the app shows goes in a `:buf` by its key, a shared canvas
	for pixels, never a pointer handed by `weak-ref`. But a `:buf` is a
	host handle for as long as it is held: one canvas a frame is fine,
	one per small thing kept is not. Many small results, images of a
	cache, come back as bytes in the answer, `(pixmap-write)`: Molecule's
	atoms, one shared canvas each, used up the node's handles and no file
	could be opened.

*	Use what is there: `Jobs`, `Farm` and `Local` of `lib/task/` are this
	protocol, the start by message, the queue, the patience, the reply
	mailbox. A task of one is a farm of one. Do not write it by hand.

*	So a design is three lists: the messages of the ideal path, the
	courtesies, and the time each side dissolves by. One with no time on
	a side is not done. `lib/task/jobs.inc` is a farm's,
	`apps/science/digits/gpu.lisp` a task's that holds state, and
	`apps/media/jukebox/app_impl.lisp`, "its tasks", an app's whose tasks
	last as long as it does: started by `open-task`, what is for one kept
	till it says it has started, a mailbox to answer on in every message
	and a new one for each thing asked, told each second the window is
	there, and started again when they say nothing of what they owe.

## A Matrix Is Made from Its Raw Variables

A transform is always made afresh from its raw variables, position,
angles, scales, never by applying a change to the matrix kept, which
drifts. A world matrix is the parent's world times the local. Keeping the
made matrix until a variable changes is fine; an inverse is made from the
fresh one.

