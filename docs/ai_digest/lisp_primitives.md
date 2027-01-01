# Lisp Primitives

What every task has with no import: the special forms of the reader and the
evaluator, the natives, each a function of the Virtual Processor bound by an
`(ffi)`, and the functions and macros of `class/lisp/root.inc`, with the class
system and the message streams, which a task has from its first line too.

What is imported, and the calls of `sys/lisp.inc` that start tasks and nodes
and find services, are in `library_primitives.md`, by subject. A name is told
in one of the two.

## Core Evaluation and Special Forms

These are the fundamental evaluation primitives and special forms recognized by
the interpreter and macro expander.

*	**`ffi`**: Foreign Function Interface. Binds a Lisp symbol to an
	underlying Virtual Processor function implementation.

	*	`(ffi path [sym flags]) -> func`

*	**`lambda`**: Creates an anonymous function template. It is no closure:
	a name in it that is not its own is looked for in the environment of
	whoever calls it, and out from there.

	*	`(lambda (param ...) body ...)`

*	**`macro`**: Creates a compile-time syntactic transformation macro.

	*	`(macro (param ...) body ...)`

*	**`quote`**: Inhibits evaluation of a form, returning the unevaluated
	expression.

	*	`(quote form)` or `'form`

*	**`quasi-quote`**: Quotes a template while permitting selective evaluation
	via unquote (`,`) and unquote-splicing (`~`).

	*	`(quasi-quote form)` or `` `form ``

*	**`progn`**: Evaluates expressions sequentially from left to right and
	returns the result of the final expression.

	*	`(progn [body ...]) -> 'form`

*	**`catch`**: Evaluates a form within an exception handler block. If an
	error or throw occurs, the fallback expression `eform` is evaluated with the
	error bound as `%0`, its text, and `%1` to `%7`, its description, name,
	object, script, file, line and frame. An `eform` that gives `:nil` throws
	the error on, to the next `catch` out.

	*	`(catch form eform) -> 'form`

*	**`throw`**: Non-local exit that unwinds the call stack to the nearest
	enclosing `catch`.

	*	`(throw str form)`

*	**`bind`**: Destructures sequence elements into local symbol bindings.

	*	`(bind (sym ...) seq) -> val`

*	**`identity`**: Returns its argument unchanged.

	*	`(identity [form]) -> :nil | form`

## Evaluation, Compilation, and Metaprogramming

Tools for runtime code evaluation, compilation lifecycle control, and macro
expansion.

*	**`eval`**: Evaluates a form within a specified, or the current,
	environment.

	*	`(eval form [env]) -> 'form`

*	**`eval-list`**: Evaluates every element of a list sequentially.

	*	`(eval-list list [env]) -> list`

*	**`apply`**: Invokes a function or lambda template with arguments provided
	as a sequence.

	*	`(apply lambda seq) -> form`

*	**`macroexpand`**: Expands macro calls recursively without evaluating the
	resulting form.

	*	`(macroexpand form) -> 'form`

*	**`prebind`**: Resolves symbol bindings and function call sites at compile
	time for O(1) performance.

	*	`(prebind form) -> form`

*	**`macrobind`**: Expands macros and prebinds symbols in a single pass.

	*	`(macrobind form) -> (prebind (macroexpand form))`

*	**`exec`**: Evaluates a macrobound form.

	*	`(exec form)`

*	**`const`**: Forces evaluation of an expression at compile time.

	*	`(const form)`

*	**`static-q`**: Produces a statically quoted, macrobound form.

	*	`(static-q form) -> 'form`

*	**`static-qq`**: Produces a statically quasi-quoted, macrobound form.

	*	`` (static-qq form) -> `form ``

*	**`static-qqp`**: Statically quasi-quotes a form with prebinding only.

	*	`` (static-qqp form) -> `form ``

*	**`read`**: Parses a single S-expression from an input stream.

	*	`(read stream [last_char]) -> :nil | (form next_char)`

*	**`read-form`**: The first S-expression of a str, not evaluated.

	*	`(read-form str) -> :nil | form`

*	**`repl`**: Initiates a Read-Eval-Print Loop on a stream.

	*	`(repl stream name) -> form`

*	**`repl-info`**: Returns the source file path and current line number of the
	active REPL stream.

	*	`(repl-info) -> (name line)`

*	**`defun` / `redefun`**: Binds a symbol to a function definition. `defun`
	guards against accidental overrides, while `redefun` allows re-binding.

	*	`(defun name ([arg ...]) body)`

	*	`(redefun name ([arg ...]) body)`

*	**`defmacro` / `redefmacro`**: Defines or redefines a macro.

	*	`(defmacro name ([arg ...]) body)`

	*	`(redefmacro name ([arg ...]) body)`

*	**`callback`**: Evaluates an application callback in a target environment.

	*	`(callback lambda env arg ...)`

*	**`setd`**: Assigns default fallback values to variables if they evaluate to
	`:nil`.

	*	`(setd sym val [sym val] ...)`

*	**`#`**: Anaphoric macro generating an inline lambda using positional
	placeholders `%0` through `%9`.

	*	`(# (< %0 %1))`

## Conditional and Control Flow Functions

Conditionals, iterative loops, and branch constructs.

*	**`if` / `ifn`**: Evaluates a test condition and branches accordingly.

	*	`(if tst form [else_form ...]) -> 'form`

	*	`(ifn tst form [else_form ...]) -> 'form`

*	**`cond` / `condn`**: Multi-way conditional branching.

	*	`(cond [(tst body)] ...) -> 'form`

	*	`(condn [(tst body)] ...) -> 'form`

*	**`when` / `unless`**: Single-branch conditionals executing bodies on
	truthy or falsy tests.

	*	`(when tst body ...) -> :nil | 'form`

	*	`(unless tst body ...) -> :nil | 'form`

*	**`while` / `until`**: Loop constructs checking conditions before each
	iteration.

	*	`(while tst [body ...]) -> :nil`

	*	`(until tst [body ...]) -> tst`

*	**`for`**: Iterates an index over an integer range.

	*	`(for start end [body ...])`

*	**`times`**: Executes a code block a fixed number of iterations.

	*	`(times num [body ...])`

*	**`case` / `pcase`**: Matches a key against values or property sets.

	*	`(case key [(match body)] ...)`

	*	`(pcase key symbols [(match body)] ...)`

*	**`inc` / `dec`**: Returns a number incremented or decremented by 1.

	*	`(inc num) -> num`

	*	`(dec num) -> num`

*	**`++` / `--`**: In-place variable mutation by an increment or decrement.

	*	`(++ var [step]) -> num`

	*	`(-- var [step]) -> num`

*	**`not`**: Logical boolean inversion.

	*	`(not form) -> :t | :nil`

*	**`or`**: Short-circuit logical OR evaluating left-to-right.

	*	`(or [tst] ...) -> :nil | tst`

*	**`and`**: Short-circuit logical AND evaluating left-to-right.

	*	`(and [tst] ...) -> :t | :nil | tst`

*	**`nor` / `nand`**: `(not (or ...))` and `(not (and ...))` as one form
	each, a macro to one `cond` or `condn`, a test at a time left to right
	till one decides, the answer only ever `:t` or `:nil`.

	*	`(nor [tst] ...) -> :t | :nil`

	*	`(nand [tst] ...) -> :t | :nil`

## Sequence Manipulation and Slicing

Unified sequence operations for lists, arrays, paths, and strings.

*	**`length`**: Returns the element count or byte length of a sequence.

	*	`(length seq) -> num`

*	**`elem-get`**: Reads an element at a zero-based index. Negative indices
	index from the end.

	*	`(elem-get seq idx) -> elem`

*	**`first` / `second` / `third` / `last`**: Fast positional element access.

	*	`(first seq) -> :nil | elem`

	*	`(second seq) -> :nil | elem`

	*	`(third seq) -> :nil | elem`

	*	`(last seq) -> :nil | elem`

*	**`rest` / `most`**: Subsequence extraction stripping extremities.

	*	`(rest seq) -> empty | seq`

	*	`(most seq) -> empty | seq`

*	**`slice`**: Extracts a sub-vector between start and end indices.

	*	`(slice seq start end) -> seq`

*	**`splice`**: Slices and merges two sequences according to an index vector.

	*	`(splice seq1 seq2 idxs) -> seq`

*	**`partition`**: Chunks a sequence into equal-sized sub-sequences.

	*	`(partition seq [cnt]) -> (seq ...)`

*	**`cat`**: Concatenates multiple sequences into a single instance.

	*	`(cat seq ...) -> seq`

*	**`slices`**: Groups contiguous integer indices into `(start end)` ranges.

	*	`(slices list) -> ((s0 e0) (s1 e1) ...)`

*	**`join`**: Joins a list of sequences with an interleaved separator.

	*	`(join seqs sep [mode]) -> seq`

*	**`unzip`**: De-interleaves a sequence into `cnt` separate lists.

	*	`(unzip seq cnt) -> seqs`

*	**`zip`**: Interleaves multiple sequences into a single sequence.

	*	`(zip seq ...) -> seq`

*	**`unique`**: Filters adjacent duplicate items from a sorted sequence.

	*	`(unique seq) -> seq`

*	**`flatten`**: Recursively unwraps nested list structures into a flat list.

	*	`(flatten list) -> list`

*	**`max-length` / `min-length`**: Finds maximum or minimum sequence lengths.

	*	`(max-length list) -> max`

	*	`(min-length list) -> min`

*	**`erase`**: Removes a range from a sequence.

	*	`(erase seq start end) -> seq`

*	**`insert`**: Inserts a sequence into another at a specified index.

	*	`(insert seq pos seq) -> seq`

*	**`replace`**: Overwrites a subsequence range with replacement elements.

	*	`(replace seq start end seq) -> seq`

*	**`rotate`**: Rotates a subsequence internally around a midpoint index.

	*	`(rotate seq start mid end) -> seq`

*	**`reverse`**: Inverts the order of elements in a sequence.

	*	`(reverse seq) -> seq`

## Sequence Searching and Matching

Searching algorithms and character-class predicates.

*	**`find` / `rfind`**: Linear element search forward or backward.

	*	`(find elem seq [idx]) -> :nil | idx`

	*	`(rfind elem seq [idx]) -> :nil | idx`

	*	In a str the element is one character. A str of more than one is an
		error. For a str in a str, `(found? text sub)` or `(substr text
		sub)`, lib/text/searching.inc.

*	**`bfind`**: Fast binary search for a byte within a sorted character
	class, as `(char-class)` of `lib/text/charclass.inc` makes one,
	`docs/lisp/charclass.md`.

	*	`(bfind char cls) -> :nil | idx`

*	**`bskip` / `bskipn`**: Scans forward skipping matching or non-matching
	characters.

	*	`(bskip cls str idx) -> idx`

	*	`(bskipn cls str idx) -> idx`

*	**`rbskip` / `rbskipn`**: Scans backward skipping matching or non-matching
	characters.

	*	`(rbskip cls str idx) -> idx`

	*	`(rbskipn cls str idx) -> idx`

## Sequence Iteration and Functional Primitives

Iterative sequence processors utilizing small, non-recursive stack allocations.

*	**`each!`**: Iterates through sequences in parallel, calling a lambda.

	*	`(each! lambda seqs [start end])`

*	**`some!`**: Iterates until the callback returns a non-`:nil` value.

	*	`(some! lambda seqs [mode start end]) -> :nil | val`

*	**`map!`**: Transforms sequence items into an output list.

	*	`(map! lambda seqs [start end out]) -> out | (...)`

*	**`reduce!`**: Accumulates values across sequence items using a reducer.

	*	`(reduce! lambda seqs init [start end]) -> val`

*	**`filter!`**: Filters sequence items based on predicate truthiness.

	*	`(filter! lambda seq [start end out]) -> out | (...)`

*	**`lines!`**: Line-by-line iterator over an input stream.

	*	`(lines! lambda stream [start end]) -> :nil | val`

*	**`!`**: Anaphoric variable representing the current iteration index in
	`...!` forms.

	*	`(!)`

*	**A span of numbers**: with an empty seqs list, `'()`, the `...!` forms
	count from `start` to `end`, the end not done, the numbers as they
	are, negative ones too, not made indexes of a seq. The lambda gets no
	args and `(!)` is each number. A start past the end counts down, as
	over a seq. The start and end not given are 0. No list of the numbers is
	made, and there is no `range`.

	*	`(each! (# (print (!))) '() 0 5)` prints 0 to 4

	*	`(map! ! '() 10 0) -> (9 8 7 6 5 4 3 2 1 0)`

	*	`(map! (const !) '() 3 7) -> (3 4 5 6)`, a list of the numbers when
		one is the thing wanted, `!` is a function of any args

	*	`(reduce! (# (+ %0 (!))) '() 0 -3 3) -> -3`

	*	a step is a count of steps and the value worked out in the lambda,
		`(* (!) 4)`, or a `while` that adds it when it is known only at run
		time: a `while` is the quicker of the two, measured

*	**`each` / `reach`**: Iterates forward or backward across sequences.

	*	`(each lambda seq ...)`

	*	`(reach lambda seq ...)`

*	**`map` / `rmap`**: Maps a lambda forward or backward over sequences.

	*	`(map lambda seq ...) -> list`

	*	`(rmap lambda seq ...) -> list`

*	**`reduce` / `rreduce`**: Accumulates a sequence forward or backward.

	*	`(reduce lambda seq [init]) -> form`

	*	`(rreduce lambda seq [init]) -> form`

*	**`filter`**: Filters elements of a sequence into a list.

	*	`(filter lambda seq) -> list`

*	**`rfilter`**: As `filter`, from the end back.

	*	`(rfilter lambda seq) -> list`

*	**`some` / `rsome`**: Finds the first truthy value forward or backward.

	*	`(some lambda seq ...) -> :nil | form`

	*	`(rsome lambda seq ...) -> :nil | form`

*	**`every`**: Tests if all items evaluate truthy, giving what the last
	one did.

	*	`(every lambda seq ...) -> :nil | form`

*	**`notany`**: Tests if all items evaluate falsy.

	*	`(notany lambda seq ...) -> :t | :nil`

*	**`notevery`**: Tests if at least one item evaluates falsy.

	*	`(notevery lambda seq ...) -> :t | :nil`

*	**`each-mergeable`**: Iterates over a sequence that can expand dynamically.

	*	`(each-mergeable lambda seq) -> seq`

## Array and List Operations

Primitives targeting mutable `:array` and `:list` data structures.

*	**`cap`**: Sets the preallocated storage capacity of an array or list.

	*	`(cap len array ...) -> array`

*	**`fill`**: Makes an array so long, every element the one given. Of a
	list, each element is the object, a reference to it for each, and those
	it had are let go; of nums, fixeds, doubles or a path, the number. A set
	or a map is refused.

	*	`(fill array length value) -> array`

*	**`clear`**: Erases all elements and resets length to zero, or with an
	index first, cuts each array there: the elements after it are let go
	of, the capacity stays as it was and nothing is copied. The index is
	as a slice's, -1 the end, so `(clear -4 a)` lets the last 3 go, and
	each array is cut by its own length. An index before the start is 0,
	all of it, and one past the end leaves the array as it is: it never
	fails for the index.

	*	`(clear [idx] array ...) -> array`

*	**`push`**: Appends one or more items to the end of an array or list.

	*	`(push array elem ...) -> array`

	*	A list takes anything, a reference each. An array of numbers or a
		raw array takes a number, or the raw bytes of a str, an array of
		numbers or a raw array of any width, in whole elements of its own;
		a list into one is an error. `docs/lisp/numerics.md`.

*	**`pop`**: Removes and returns the final element.

	*	`(pop array) -> elem | :nil`

*	**`elem-set`**: Modifies an element at a given index.

	*	`(elem-set array idx elem) -> array`

*	**`elem-erase`**: Takes the element at an index out of the array itself,
	the last element put in its place. Nothing is moved up, so it costs the
	same however long the array is, but the order is not kept: `(erase)` is
	the one that keeps it, and gives a new sequence. An index of `:nil`
	takes nothing out, so what may not be there needs no `(if)`:
	`(elem-erase names (find "bert" names))`.

	*	`(elem-erase array idx) -> array`

*	**`elem-erase2`**: As `elem-erase`, the element at an index and the next,
	the last pair put in their place, for an array of keys and values one
	after another. `(pfindi)` of a pmap gives such an index. Two elements
	that are of different pairs, counted from the end, are
	`not_valid_index`. An index of `:nil` takes nothing out.

	*	`(elem-erase2 array idx) -> array`

*	**`merge`**: Merges items into a destination list ensuring set uniqueness.

	*	`(merge dlist slist) -> dlist`

*	**`pivot`**: Quick-sort array partitioning primitive around a pivot index.

	*	`(pivot lambda list start end)`

*	**`lmatch?`**: Checks that two lists are of one length and of the very
	same objects, as symbols are, a `&` in the second matching anything.

	*	`(lmatch? list list) -> :nil | :t`

*	**`copy`**: Creates a deep copy of a list or form, the list and every
	list in it. What is not a list is not copied, it is the same object in
	both, and `(cat lst)` is the copy of one level alone.

	*	`(copy form) -> 'form`

*	**`sort` / `usort`**: In-place list sorting and unique-sorting. `sort`
	is native, a quicksort; `cmp`, its default, of strs and syms, and `-`
	of numbers all of one class are compared without a call, any other
	fcmp is applied each time.

	*	`(sort list [fcmp start end]) -> list`

	*	`(usort list [fcmp start end]) -> list`

*	**`swap`**: Exchanges the elements at two indices.

	*	`(swap list idx1 idx2) -> list`

*	**`shuffle`**: Pseudo-randomly shuffles list elements.

	*	`(shuffle list [start end]) -> list`

*	**`lists`**: Allocates `n` independent, mutable empty lists.

	*	`(lists n) -> ((list0) ... (listn-1))`

## Property Sets and Property Maps (`pset`, `pmap`)

Flat array-backed property maps and sets optimized for symbol keys.

*	**`pset`**: Constructs a new property set from keys.

	*	`(pset [key ...]) -> pset`

*	**`pmap`**: Constructs a new property map from key-value pairs.

	*	`(pmap [key val ...]) -> pmap`

*	**`pinsert`**: Inserts keys or key-value pairs into a property collection.

	*	`(pinsert props key [val] ...) -> props`

*	**`perase`**: Erases one or more keys from a property collection.

	*	`(perase props key [key] ...) -> props`

*	**`pfind`**: Looks up a key, giving the value of it in a map, the key
	itself in a set.

	*	`(pfind props key) -> val | key | :nil`

*	**`pfindi`**: Looks up a key, returning the raw element index.

	*	`(pfindi props key) -> idx | :nil`

## Predicates and Type Checking

Type inspection and structural verification predicates.

*	**`lambda?` / `macro?`**: Checks if an object is a function or macro.

	*	`(lambda? form) -> :t | :nil`

	*	`(macro? form) -> :t | :nil`

*	**`quote?` / `quasi-quote?`**: Checks if an object is a quote form.

	*	`(quote? form) -> :t | :nil`

	*	`(quasi-quote? form) -> :t | :nil`

*	**`array?` / `list?` / `list??`**: Type hierarchy tests for
	collections. One `?` is true of the class and of every class built on
	it, a list is an array, a map is a list. Two is true of that class
	itself and no other. `:array` is only a base, of `:list`, the containers
	of counted references, and of `:nums`, raw numbers: none is made of it
	alone, so it has no `array??`.

	*	`(array? form) -> :t | :nil`

	*	`(list? form) -> :t | :nil`

	*	`(list?? form) -> :t | :nil`

*	**`pset?` / `pmap?`**: Checks for property set or map instances.

	*	`(pset? form) -> :t | :nil`

	*	`(pmap? form) -> :t | :nil`

*	**`num?` / `fixed?` / `double?` / `float?` / `num??` / `fixed??` /
	`double??` / `float??`**: Numerical scalar type checks. A double and a
	float are each a fixed, and a fixed is a num, `num??` is a num that is
	none of them, `fixed??` a fixed that is not a double or a float.

	*	`(num? form) -> :t | :nil`

	*	`(num?? form) -> :t | :nil`

	*	`(fixed? form) -> :t | :nil`

	*	`(fixed?? form) -> :t | :nil`

	*	`(double? form) -> :t | :nil`

	*	`(double?? form) -> :t | :nil`

	*	`(float? form) -> :t | :nil`

	*	`(float?? form) -> :t | :nil`

*	**`nums?` / `fixeds?` / `doubles?` / `floats?` / `nums??` / `fixeds??` /
	`doubles??` / `floats??`**: Numeric vector type checks, and for one that is
	that class itself. A floats is packed, 4 bytes an element, its elements
	given out and taken in as floats.

	*	`(nums? form) -> :t | :nil`

	*	`(nums?? form) -> :t | :nil`

	*	`(fixeds? form) -> :t | :nil`

	*	`(fixeds?? form) -> :t | :nil`

	*	`(doubles? form) -> :t | :nil`

	*	`(doubles?? form) -> :t | :nil`

	*	`(floats? form) -> :t | :nil`

	*	`(floats?? form) -> :t | :nil`

*	**`bytes?` / `shorts?` / `ints?`**: Raw storage vector type checks.

	*	`(bytes? form) -> :t | :nil`

	*	`(shorts? form) -> :t | :nil`

	*	`(ints? form) -> :t | :nil`

*	**`func?` / `str?` / `str??` / `sym?` / `env?` / `seq?`**: Core object type
	checks. A symbol is a str, `str??` is a str that is not one.

	*	`(str?? form) -> :t | :nil`

	*	`(func? form) -> :t | :nil`

	*	`(str? form) -> :t | :nil`

	*	`(sym? form) -> :t | :nil`

	*	`(env? form) -> :t | :nil`

	*	`(seq? form) -> :t | :nil`

*	**`lambda-func?` / `macro-func?`**: Checks if a list is a lambda/macro.

	*	`(lambda-func? form) -> :t | :nil`

	*	`(macro-func? form) -> :t | :nil`

*	**`nil?` / `atom?` / `empty?` / `nempty?`**: Structural predicates.

	*	`(nil? o) -> :t | :nil`

	*	`(atom? o) -> :t | :nil`

	*	`(empty? form) -> :t | :nil`

	*	`(nempty? form) -> :t | :nil`

*	**`msafe?`**: Checks if a form can be evaluated repeatedly in macros
	without side-effect hazards.

	*	`(msafe? o) -> :t | :nil`

*	**`neg?` / `pos?` / `odd?` / `even?`**: Numerical properties.

	*	`(neg? num) -> :t | :nil`

	*	`(pos? num) -> :t | :nil`

	*	`(odd? num) -> :t | :nil`

	*	`(even? num) -> :t | :nil`

*	**`within`**: Is a number one of a group of an `(enums)`, `_first` to
	`_last`, or of the run `lo` to `hi`, both of them in. A macro, what is a
	constant is put in as it expands.

	*	`(within num group) -> :t | :nil`

	*	`(within num lo hi) -> :t | :nil`

## Numeric, Math, and Vector Operations

Arithmetic, bitwise math, trigonometry, and numerical vector operations.

### Comparison and Arithmetic Operators

*	**`=` / `/=` / `<` / `>` / `<=` / `>=`**: Scalar numeric comparisons.

	*	`(= num num ...) -> :t | :nil`

*	**`+` / `-` / `*` / `/` / `%`**: Arithmetic addition, subtraction,
	multiplication, division, and modulo.

	*	`(+ num num ...) -> num`

*	**`min` / `max`**: Minimum or maximum of numbers.

	*	`(min num num ...) -> num`

	*	`(max num num ...) -> num`

*	**`neg` / `abs` / `sign` / `sqrt`**: Numeric transformations.

	*	`(neg num) -> num`

	*	`(abs num) -> num`

	*	`(sign num) -> -1 | 0 | 1`

	*	`(sqrt num) -> num`

### Bitwise and Bitfield Operators

*	**`>>` / `>>>` / `<<`**: Logical right shift, arithmetic right shift, and
	left shift.

	*	`(>> num cnt) -> num`

	*	`(>>> num cnt) -> num`

	*	`(<< num cnt) -> num`

*	**`logand` / `logior` / `logxor` / `lognot`**: Bitwise boolean operations.

	*	`(logand [num] ...) -> num`

	*	`(logior [num] ...) -> num`

	*	`(logxor [num] ...) -> num`

	*	`(lognot num) -> num`

*	**`bitcnt` / `ntz` / `nto` / `nlz` / `nlo`**: Bit inspection operations.

	*	`(bitcnt n) -> num`

	*	`(ntz num) -> num`

	*	`(nto num) -> num`

	*	`(nlz num) -> num`

	*	`(nlo num) -> num`

### Numerical Types and Conversion

*	**`n2i` / `n2q` / `n2d` / `n2f`**: Inter-type numerical conversion between
	integer, fixed-point (48.16), 64-bit double and 32-bit float. A float holds
	the 32 bits of an IEEE single in the low half of its value, its arithmetic,
	compares and maths in 32 bits, as a GPU's are, by the `f_` routines of
	`sys/math` as a double's are by the `d_`.

	*	`(n2i num) -> num`

	*	`(n2q num) -> fixed`

	*	`(n2d num) -> double`

	*	`(n2f num) -> float`

*	**`num`**: Interns a 64-bit integer.

	*	`(num num) -> num`

*	**`random`**: Returns a pseudo-random integer within `[0, num)`.

	*	`(random num) -> num`

*	**`log2` / `pow` / `align`**: Mathematical powers and alignment. A power
	is of two integers, two fixeds or two doubles, the answer of their kind.

	*	`(log2 num) -> num`

	*	`(pow num power) -> num`

	*	`(align num div) -> num`

### Scalar Maths: Fixed, Double and Float

*	**`exp` / `log` / `tanh`**: The exponential, natural log and hyperbolic
	tangent of a double or a float, the answer of its kind; of a fixed, an
	error.

	*	`(exp double | float) -> double | float`

	*	`(log double | float) -> double | float`

	*	`(tanh double | float) -> double | float`

*	**`clamp`**: A number held between two others.

	*	`(clamp x lo hi) -> x`

*	**`sign-extend`**: The low bits of a two's complement number as that
	number.

	*	`(sign-extend v bits) -> num`

*	**`double-to-str`**: A double or a float as text, to so many places.

	*	`(double-to-str double [precision]) -> str`

*	**`sin` / `cos`**: Sine and cosine of a fixed, a double or a float, the
	answer of its kind.

	*	`(sin fixed | double | float) -> fixed | double | float`

	*	`(cos fixed | double | float) -> fixed | double | float`

*	**`asin` / `acos` / `atan` / `atan2`**: The angle of a sine, a cosine or
	a tangent, and of the point `x y`, both of one kind, right round the
	circle, in radians. Of a double or a float, the answer of its kind.

	*	`(asin double | float) -> double | float`

	*	`(acos double | float) -> double | float`

	*	`(atan double | float) -> double | float`

	*	`(atan2 y x) -> double | float`

*	**`frac` / `floor` / `ceil` / `recip`**: Fractional part, floor, ceiling,
	and reciprocal, of a fixed, a double or a float, the answer of its kind.

	*	`(frac fixed) -> fixed`

	*	`(floor fixed) -> fixed`

	*	`(ceil fixed) -> fixed`

	*	`(recip fixed) -> fixed`

*	**`quant`**: Quantizes a double to a specified tolerance, of doubles
	only.

	*	`(quant double tol) -> double`

### Numeric Vector Operations (`nums`, `fixeds`, `doubles`, `floats`)

Vector operations across packed numeric vectors, each of the one class, the
destination too, `nums-convert` alone taking two kinds. The raw storage
vectors, `bytes`, `shorts` and `ints`, do no maths: they are converted to
and from the others by `nums-convert`.

*	**`nums-add` / `nums-sub` / `nums-mul` / `nums-div` / `nums-mod`**:
	Element-wise vector arithmetic.

	*	`(nums-add nums nums [nums]) -> nums`

	*	`(nums-sub nums nums [nums]) -> nums`

	*	`(nums-mul nums nums [nums]) -> nums`

	*	`(nums-div nums nums [nums]) -> nums`

	*	`(nums-mod nums nums [nums]) -> nums`

*	**`nums-abs` / `nums-scale`**: Vector absolute value and scaling.

	*	`(nums-abs nums [nums]) -> nums`

	*	`(nums-scale nums scale [nums]) -> nums`

*	**`nums-convert`**: A vector of any kind of number into one of any kind,
	nums, fixeds, doubles or floats, or the raw bytes, shorts and ints, the
	destination made the source's length, each element converted as its
	scalar would be; into raw storage each its low bits, out of it read
	unsigned, or sign extended if signed.

	*	`(nums-convert src dst [signed]) -> dst`

*	**`nums-add-scaled`**: The first vector plus the second times a scale,
	in one pass, as `nums-scale` then `nums-add` without the vector between.

	*	`(nums-add-scaled nums nums scale [nums]) -> nums`

*	**`nums-min` / `nums-max`**: Element-wise minimum and maximum.

	*	`(nums-min nums nums [nums]) -> nums`

	*	`(nums-max nums nums [nums]) -> nums`

*	**`nums-sum` / `nums-dot`**: Vector reduction sum and dot-product.

	*	`(nums-sum nums) -> num`

	*	`(nums-dot nums nums) -> num`

*	**`fixeds-frac` / `fixeds-floor` / `fixeds-ceil`**: Vector fixed-point
	rounding.

	*	`(fixeds-frac fixeds [fixeds]) -> fixeds`

	*	`(fixeds-floor fixeds [fixeds]) -> fixeds`

	*	`(fixeds-ceil fixeds [fixeds]) -> fixeds`

*	**`doubles-quant`**: Quantizes an entire vector of double numbers.

	*	`(doubles-quant doubles tol [doubles]) -> doubles`

*	**`mat4x4-mul`**: 4x4 matrix multiplication.

	*	`(mat4x4-mul doubles doubles [doubles]) -> doubles`

*	**`mat4x4-vec4-mul` / `mat4x4-vec3-mul`**: Matrix-vector transformation.

	*	`(mat4x4-vec4-mul doubles doubles [doubles]) -> doubles`

	*	`(mat4x4-vec3-mul doubles doubles [doubles]) -> doubles`

## String and Character Functions

*	**`str`**: Serializes any Lisp expression to a string.

	*	`(str form) -> str`

*	**`str-to-num` / `str-to-double` / `str-to-float`**: String numeric parsing.

	*	`(str-to-num str) -> num | fixed`, as the reader reads a number:
		`"42"` an integer, `"2.5"` a `:fixed`, `"0x1F"` and `"0b11"` by
		their base, a word `0`. It ends at the first that is no digit, a
		second point too: `"1.2.3"` is `1.2`

	*	`(str-to-double str) -> double`

	*	`(str-to-float str) -> float`

*	**`char` / `code`**: Character creation and character extraction.

	*	`(char num [width]) -> str`

	*	`(code str [width idx]) -> num`

*	**`char-be` / `code-be`**: The same with the high byte first, as a file
	or the net has them, at any place, natives.

	*	`(char-be num [width]) -> str`

	*	`(code-be str [width idx]) -> num`

*	**`get-float` / `set-float`**: A float read from or written into a str
	at a byte index.

	*	`(get-float str idx) -> float`

	*	`(set-float str idx float) -> str`

*	**`expand` / `compress`**: Tab expansion and space compression.

	*	`(expand str tab_width idx) -> str`

	*	`(compress str tab_width idx) -> str`

*	**`hex-encode` / `hex-decode`**: Hexadecimal encoding and decoding.

	*	`(hex-encode str) -> str`

	*	`(hex-decode str) -> str`

*	**`cmp`**: Lexicographical comparison of two strings.

	*	`(cmp str str) -> + | 0 | -`

*	**`save` / `load`**: A str written to a file, and all of a file as a str,
	`:nil` if there is none.

	*	`(save str path) -> str`

	*	`(load path) -> :nil | str`

*	**`str-alloc`**: Preallocates an empty string buffer of given byte size.

	*	`(str-alloc size) -> str`

*	**`starts-with` / `ends-with`**: Prefix and suffix matching.

	*	`(starts-with str str) -> :t | :nil`

	*	`(ends-with str str) -> :t | :nil`

*	**`escape` / `unescape`**: Escape character processing.

	*	`(escape str) -> str`

	*	`(unescape str) -> str`

*	**`split`**: Splits a string by delimiter characters.

	*	`(split str [cls]) -> strs`

*	**`reflow`**: Words laid out as lines of a width.

	*	`(reflow words line_width [indent tab_width]) -> lines`

*	**`to-upper` / `to-lower`**: ASCII case conversion.

	*	`(to-upper str) -> str`

	*	`(to-lower str) -> str`

*	**`ascii-code` / `ascii-char` / `ascii-upper` / `ascii-lower`**: Character
	conversions.

	*	`(ascii-code char) -> num`

	*	`(ascii-char num) -> char`

	*	`(ascii-upper num) -> num`

	*	`(ascii-lower num) -> num`

*	**`num-to-utf8`**: Encodes a Unicode code point to a UTF-8 string.

	*	`(num-to-utf8 num) -> str`

*	**`byte-to-hex-str` / `short-to-hex-str` / `int-to-hex-str` /
	`long-to-hex-str`**: Hex string formatters.

	*	`(byte-to-hex-str num) -> str`

	*	`(short-to-hex-str num) -> str`

	*	`(int-to-hex-str num) -> str`

	*	`(long-to-hex-str num) -> str`

*	**`trim` / `trim-start` / `trim-end`**: Strips spaces, or the characters
	of a class.

	*	`(trim str [cls]) -> str`

	*	`(trim-start str [cls]) -> str`

	*	`(trim-end str [cls]) -> str`

*	**`pad` / `rpad`**: A form as text of a width, padded on the left, so it
	lines up on the right, or on the right, so it lines up on the left.

	*	`(pad form width [str]) -> str`

	*	`(rpad form width [str]) -> str`

*	**`get-ubyte` / `get-ushort` / `get-uint` / `get-long` / `get-double` /
	`get-byte` / `get-short` / `get-int`**: Typed memory getters from strings
	or objects.

	*	`(get-ubyte obj idx) -> num`

*	**`get-ushort-be` / `get-uint-be` / `get-short-be` / `get-int-be` /
	`get-long-be` / `get-double-be`**: The same of a file's or the net's
	bytes, the high byte first, at any place of them: the typed getters above
	are of memory at its natural alignment, these the `+type_*_be` fields of
	`(obj-get)`.

	*	`(get-short-be str idx) -> num`

*	**`get-str` / `get-cstr`**: Substring and null-terminated string getters.

	*	`(get-str obj idx bytes) -> str`

	*	`(get-cstr obj idx) -> str`

*	**`set-byte` / `set-short` / `set-int` / `set-long` / `set-double` /
	`set-str`**: Typed memory setters for strings or objects.

	*	`(set-byte obj idx val) -> str`

*	**`set-short-be` / `set-int-be` / `set-long-be` / `set-double-be`**:
	The same, the high byte first, at any place.

	*	`(set-int-be str idx num) -> str`

## Symbol Functions

*	**`sym`**: Interns a string into a unique symbol.

	*	`(sym str) -> sym`

*	**`gensym`**: Generates a new, globally unique interned symbol.

	*	`(gensym) -> sym`

## Environment and Variable Binding

Environments and the variables in them. A name is looked for in the current
environment and out through its parents, those of the callers.

*	**`defq` / `setq`**: Defines a variable in the current environment, or
	sets one where it is found, here or in a parent.

	*	`(defq sym val [sym val] ...) -> val`

	*	`(setq sym val [sym val] ...) -> val`

*	**`def` / `set`**: Defines or mutates variables in an explicit target
	environment.

	*	`(def env sym val [sym val] ...) -> val`

	*	`(set env sym val [sym val] ...) -> val`

*	**`get` / `def?`**: Resolves symbol values via scope traversal or local
	lookup.

	*	`(get sym [env]) -> :nil | val`

	*	`(def? sym [env]) -> :nil | val`

*	**`undef`**: Unbinds symbols from a specified environment.

	*	`(undef env sym [sym] ...) -> env`

*	**`env`**: The current environment, or given a number of buckets, a new
	empty one.

	*	`(env [num]) -> env`

*	**`penv`**: Returns the parent environment of a scope.

	*	`(penv [env]) -> :nil | env`

*	**`env-push` / `env-pop`**: Pushes or pops the current scope of the
	environment chain. Every push must be paired with a pop.

	*	`(env-push [env]) -> 'env`

		With no argument, pushes a new empty environment whose parent is the
		current environment. Given an environment, pushes that environment
		instead, linking its parent to the current environment. The given
		environment must not currently have a parent, eg. a fresh `(env 1)`
		or one previously returned by `(env-pop)`. Returns the new current
		environment.

	*	`(env-pop) -> 'env`

		Takes no arguments. Makes the parent of the current environment
		current again, clears the popped environment's parent link, so it
		holds no reference to the scope it was pushed on, and returns the
		popped environment.

	Pushing a user environment splices its bindings into the scope chain, so
	code can read and `setq` them as plain variables, and the environment can
	be pushed again later:

		(defq state (env 1))
		(def state 'count 0)
		(env-push state)
		(++ count)
		(env-pop)
		(get 'count state) -> 1

*	**`env-resize`**: Gives an environment another number of buckets.

	*	`(env-resize num [env]) -> env`

*	**`env-copy`**: Clones an environment.

	*	`(env-copy env num) -> env`

*	**`tolist`**: Converts an environment into a list of `(sym val)` bindings.

	*	`(tolist env) -> ((sym val) ...)`

*	**`let` / `let*`**: An environment of its own round a body, its variables
	bound all at once or one after another.

	*	`(let ([(sym val) ...]) body ...)`

	*	`(let* ([(sym val) ...]) body ...)`

*	**`export` / `export-symbols` / `export-classes`**: Exports bindings to
	enclosing environments.

	*	`(export env symbols)`

	*	`(export-symbols symbols)`

	*	`(export-classes classes)`

## Data Structure Constructors

*	**`list`**: Constructs a general Lisp list.

	*	`(list [elem ...]) -> list`

*	**`nums`**: Constructs a 64-bit integer vector, the long of the raw sizes
	too.

	*	`(nums [num ...]) -> nums`

*	**`fixeds`**: Constructs a 48.16 fixed-point vector.

	*	`(fixeds [fixed ...]) -> fixeds`

*	**`doubles` / `floats`**: Construct a vector of 64-bit doubles, or of
	32-bit floats packed 4 bytes an element.

	*	`(doubles [double ...]) -> doubles`

	*	`(floats [float ...]) -> floats`

*	**`bytes`**, **`shorts`**, **`ints`**: Construct raw storage of 1, 2 and 4
	byte elements, each a number's low bits, read back never sign extended;
	`nums` is the 8 byte one.

	*	`(bytes [num ...]) -> bytes`

	*	`(shorts [num ...]) -> shorts`

	*	`(ints [num ...]) -> ints`

*	**`path`**: Constructs a 2D vector graphic path.

	*	`(path [fixed ...]) -> path`

*	**`dim`**: Constructs an N-dimensional tensor wrapping a flat array.

	*	`(dim nums array) -> dim`

*	**`dim-get` / `dim-set`**: Reads or writes elements in an N-dimensional
	array.

	*	`(dim-get dim nums) -> elem`

	*	`(dim-set dim nums elem) -> array`

## Stream and I/O Functions

Stream interfaces for files, memory buffers, pipes, and standard I/O.

*	**`io-stream`**: Returns a handle to standard I/O streams (`"stdin"`,
	`"stdout"`, `"stderr"`).

	*	`(io-stream io) -> :nil | stream`

*	**`string-stream`**: Constructs a stream backed by an in-memory string.

	*	`(string-stream str) -> stream`

*	**`file-stream`**: Opens a file stream.

	*	`(file-stream path [mode]) -> :nil | stream`

*	**`memory-stream`**: Constructs a dynamically expanding memory stream.

	*	`(memory-stream) -> stream`

*	**`lisp-stream`**: A stream made of functions, read and written by all
	there is that reads and writes one. `fill`, of none, gives the next str,
	`:nil` or `""` at the end, anything else being a fault. `seek`, of
	`(offset whence)`, gives where it is then. `write`, of `(data flush)`,
	makes it one to write to. `docs/ai_digest/streams.md`.

	*	`(lisp-stream fill [seek write]) -> stream`

*	**`stream-fault`**: What a stream that ended of a fault ended of, `:nil`
	for any other. A read of it gives the end, as at any end, this says which
	it was.

	*	`(stream-fault stream) -> :nil | fault`

*	**`read-char` / `write-char`**: Character-level stream I/O.

	*	`(read-char stream [width]) -> :nil | num`

	*	`(write-char stream list|num [width]) -> bytes`

*	**`read-char-be` / `write-char-be`**: The same with the high byte first.

	*	`(read-char-be stream [width]) -> :nil | num`

	*	`(write-char-be stream list|num [width]) -> bytes`

*	**`read-blk` / `write-blk`**: Block-level stream byte transfer.

	*	`(read-blk stream bytes) -> :nil | str`

	*	`(write-blk stream str) -> bytes`

*	**`read-line` / `write-line`**: Text line stream I/O.

	*	`(read-line stream) -> :nil | str`

	*	`(write-line stream str) -> bytes`

*	**`read-avail` / `stream-avail`**: The bytes a stream has in its buffer,
	not read yet, taken out of it as a str, or how many there are.

	*	`(read-avail stream) -> str`

	*	`(stream-avail stream) -> num`

*	**`stream-flush`**: Flushes unwritten stream buffers to host sinks.

	*	`(stream-flush stream) -> stream`

*	**`stream-seek`**: Moves to an offset from the start, 0, from where it
	is, 1, or from the end, 2, giving the position then, -1 for an error.

	*	`(stream-seek stream offset whence) -> num | -1`

*	**`read-bits` / `write-bits`**: Bitfield stream I/O using a state tuple,
	a nums of two.

	*	`(read-bits stream (nums bit_pool bit_pool_size) num_bits)
		-> (data|-1)`

	*	`(write-bits stream (nums bit_pool bit_pool_size) data num_bits)
		-> stream`

*	**`fill-bits` / `copy-bits`**: Batch bitstream replication primitives.

	*	`(fill-bits stream (nums bit_pool bit_pool_size) data num_bits cnt)
		-> stream`

	*	`(copy-bits wstream rstream (nums wbit_pool wbit_pool_size) (nums
		rbit_pool rbit_pool_size) num_bits cnt) -> wstream`

*	**`flush-bits`**: Flushes partial bytes remaining in a bit pool to a stream.

	*	`(flush-bits stream (nums bit_pool bit_pool_size))`

*	**`load-stream`**: Reads a file directly into an active string-stream.

	*	`(load-stream path) -> :nil | stream`

*	**`read-ubyte` / `read-ushort` / `read-uint` / `read-byte` /
	`read-short` / `read-int` / `read-long`**: Typed binary stream getters.

	*	`(read-ubyte stream) -> num`

*	**`write-byte` / `write-short` / `write-int` / `write-long`**: Typed binary
	stream writers.

	*	`(write-long stream list|num) -> bytes`

*	**`read-ushort-be` / `read-uint-be` / `read-short-be` / `read-int-be` /
	`read-long-be` / `write-short-be` / `write-int-be` / `write-long-be`**:
	The same, the high byte first.

	*	`(read-uint-be stream) -> num`

*	**`in-stream` / `in-next-msg` / `in-mbox`**: Message-driven input stream
	endpoints.

	*	`(in-stream) -> in_stream`

	*	`(in-next-msg in_stream) -> msg`

	*	`(in-mbox in) -> mbox`

*	**`in-get-state` / `in-set-state`**: Stream lifecycle state inspection.

	*	`(in-get-state in) -> num`

	*	`(in-set-state in num) -> in`

*	**`out-stream` / `out-set-state`**: Message-driven output stream endpoints.

	*	`(out-stream mbox) -> out_stream`

	*	`(out-set-state out num) -> out`

*	**`create-stdio` / `stdio-get-args`**: Process stdio encapsulation.

	*	`(create-stdio) -> stdio`

	*	`(stdio-get-args stdio) -> cmd_line`

*	**`prin` / `print`**: Standard output printing with or without newlines.

	*	`(prin [form] ...) -> :nil`

	*	`(print [form] ...) -> :nil`

## Object and Class System

Object-oriented dispatch, class inheritance, and property modeling.

*	**`.`**: Direct O(1) method dispatch on class vtables.

	*	`(. env sym [...]) -> form`

*	**`defclass`**: Defines an object class inheriting from a base class.

	*	`(defclass Name ([arg ...]) (super ...)|:nil body ...)`

*	**`defmethod`**: Binds a concrete method implementation to a class vtable.

	*	`(defmethod name ([arg ...]) body ...)`

*	**`defabstractmethod`**: Declares an abstract method stub.

	*	`(defabstractmethod name ([arg ...]))`

*	**`deffimethod`**: Binds a method directly to an FFI entry point.

	*	`(deffimethod name ffi)`

*	**`defgetmethod` / `defsetmethod`**: Auto-generates property getters and
	setters.

	*	`(defgetmethod :field)`

	*	`(defsetmethod :field)`

*	**`defproxymethod`**: Auto-generates proxy delegators to child fields.

	*	`(defproxymethod name args field [ret_flag])`

*	**`.?`**: Tests if an object implements a given method.

	*	`(.? this method) -> :nil | lambda`

*	**`.super`**: Invokes a superclass method implementation explicitly.

	*	`(.super this :method [arg ...])`

*	**`.->`**: Macro for chaining method invocations on an object instance.

	*	`(.-> this form ...)`

*	**`raise` / `lower`**: Properties of `this` put in local variables, and
	local variables put back in its properties.

	*	`(raise field | (sym val) ...)`

	*	`(lower field | (field sym) ...)`

*	**`type-of`**: Returns the type inheritance chain of an object, the
	classes it is built on in order, `:obj` left out, and its own class last,
	so `(type-of (list))` is `(:seq :array :list)`.

	*	`(type-of obj) -> (... class)`

*	**`hash`**: Computes an object's numeric hash code.

	*	`(hash obj) -> num`

*	**`eql` / `nql`**: Equality and inequality predicates.

	*	`(eql obj obj) -> :nil | :t`

	*	`(nql obj obj) -> :nil | :t`

## Low-Level Object and Memory Layout

Raw fields of an object and its address. Named fields of one, `structure`,
`getf`, `setf`, `getf->` and `setf->`, and named numbers, `enums`, `bits`,
`bits?` and `bit-mask`, are told in `library_primitives.md`.

*	**`obj-get`**: Reads raw typed memory at an offset within an object.

	*	`(obj-get obj offset type) -> val`

*	**`obj-set`**: Writes raw typed memory at an offset within an object.

	*	`(obj-set obj offset type val) -> obj`

	*	A type of more than 0 is a count of bytes, and val what has that
		many as raw data: a str, an array of numbers or a raw array, a
		`bytes`, a `shorts` or an `ints`.

*	**`weak-ref`**: Obtains the raw numeric memory address of an object.

	*	`(weak-ref obj) -> num`

*	**`obj-ref`**: Reconstructs an object reference from a memory address.

	*	`(obj-ref num) -> obj`

## Mailbox, Networking, and Inter-Process Communication (IPC)

Location-transparent messaging using ephemeral `netid` addresses. What finds a
service and asks it, `mail-entries`, `mail-service`, `mail-await`, `mail-ask`,
`mail-read-timeout` and the rest, is in `library_primitives.md`, Distributed
Messaging.

*	**`mail-mbox`**: Allocates an ephemeral mailbox `netid` on the local node.

	*	`(mail-mbox) -> netid`

*	**`mail-declare`**: Advertises a named service endpoint to the cluster.

	*	`(mail-declare mbox name info) -> entry`

	The entry is a str of the service's key, of the class `:entry`. The
	service is there as long as the entry is held, and is forgotten when it
	is let go of: at its task's end, as an error goes up past it, or by
	`(setq entry :nil)`.

*	**`mail-nodes`**: The nodes known on the network, each a str of the node
	id, then the id of the machine the node is on.

	*	`(mail-nodes) -> (str ...)`

*	**`mail-enquire`**: The services of the network whose names start so,
	each as text, `"name,mailbox,system,info"`, the ids in hex.
	`(mail-entries name)` gives them split and read.

	*	`(mail-enquire prefix) -> (service_entry ...)`

*	**`mail-poll`**: Polls a list of mailboxes for pending messages without
	blocking.

	*	`(mail-poll mboxs) -> :nil | idx`

*	**`mail-validate`**: Checks whether a mailbox ID is currently valid and
	alive.

	*	`(mail-validate mbox) -> :t | :nil`

*	**`mail-read`**: Blocks until a message is delivered to a mailbox.

	*	`(mail-read mbox) -> :nil | msg`

*	**`mail-select`**: Blocks on multiple mailboxes, returning the index of the
	first ready mailbox.

	*	`(mail-select mboxs) -> idx`

*	**`mail-send`**: Dispatches a message to a destination `netid`. The message
	is a str, or a class built on one.

	*	`(mail-send mbox str)`

*	**`mail-timeout`**: A message mailed to a mailbox of this node in so many
	microseconds, one of the id. A time of 0 takes away every timeout of the
	mailbox.

	*	`(mail-timeout mbox us id) -> mbox`

## Task and Kernel Management

Task concurrency and cooperative scheduling. What starts a task, `open-task`,
`open-child`, `open-remote` and `open-pipe`, with `task-band`, `task-breathe`,
`task-mboxes` and `task-nodeid`, is in `library_primitives.md`, Kernel and
Task Management.

*	**`kernel-stats`**: What the kernel of this node has counted, a nums.

	*	`(kernel-stats [flush]) -> (task_count mem_total mem_avail
		max_stack idle_time mem_inuse)`

	`idle_time` is how long, in microseconds and in all, the node has had no
	task ready to run. Ask twice: what of the time between was not idle is
	how hard the node worked, one task flat out is all of it, forty asleep
	are none. `(kernel-stats :t)` first lets go of what is kept to be used
	again, the numbers and symbols no one holds, the textures of the fonts
	and the free blocks, so `mem_total` less `mem_avail` is what is held.

*	**`load-path`**: The folder, from the root of the tree, that compiled
	functions are loaded from, of the architecture of the boot image. `os`,
	`cpu` and `abi` are the host's.

	*	`(load-path) -> path`

*	**`task-server`**: This task binds functions first of the server of
	files of a folder, that folder's files under the load path before the
	boot image's, as a task sent from another system does. `""` is none
	again. With none given, the folders of the servers of the node.

	*	`(task-server [folder]) -> :t | (folder ...)`

*	**`task-place`**: Native functions, a str of them, put in the task's
	server and bound, `:nil` if they can not be.

	*	`(task-place natives) -> :t | :nil`

*	**`task-flags`**: Returns the flag bitmask of the active task.

	*	`(task-flags) -> flags`

*	**`task-mbox`**: Returns the primary default mailbox `netid` of the active
	task.

	*	`(task-mbox) -> netid`

*	**`task-count`**: Adjusts or queries the task load bias on the current node.

	*	`(task-count bias) -> count`

*	**`task-sleep`**: Cooperatively suspends the task for a duration in
	microseconds (`0` yields execution). An error if the task is to stop.

	*	`(task-sleep usec) -> :t`

*	**`task-slice`**: Cooperatively yields execution if the time quantum has
	elapsed. An error if the task is to stop.

	*	`(task-slice) -> ()`

*	**`task-priority` / `task-apps?`**: The band this task runs in, a
	`+tk_priority_*` of `sys/task/struct.inc`, one out of range the band of
	apps, what `(task-band)` calls; and is a task of the band of apps of this
	node ready to run, what a bot asks before it gives way.

	*	`(task-priority band) -> :t`

	*	`(task-apps?) -> :t | :nil`

## Platform Implementation Interface (PII)

Direct host operating system primitives provided by the host engine. Those
that ask first if the host is new enough, `host-new?`, `pii-kill`, `pii-post`,
`pii-rename` and `pii-fsync`, and the nodes of this machine, `node-spawn`,
`node-net`, `node-stop` and the rest, are in `library_primitives.md`, Platform
Implementation Interface.

*	**`pii-dirlist`**: Reads the contents of a directory on the host file
	system.

	*	`(pii-dirlist path) -> info`

	*	The info is each entry as its name, a comma, its kind and a comma:
		`f` a file, `d` a folder, `l` a link to a file. `.` and `..`, a link
		to a folder, and anything else, are left out, so a walk of the tree
		can not go round a link for ever. `(dir-list path)` gives it as two
		lists, the names and the kinds.

*	**`pii-fstat`**: Retrieves modification time, file size, and mode of a host
	path.

	*	`(pii-fstat path) -> (mtime fsize mode) | :nil`

*	**`pii-read-char` / `pii-write-char`**: Unbuffered character I/O on host
	file descriptors.

	*	`(pii-read-char fd) -> char`

	*	`(pii-write-char fd char) -> char`

*	**`pii-remove`**: Deletes a file on the host file system.

	*	`(pii-remove path) -> num`

*	**`pii-time`**: Reads the host clock of day in microseconds, the
	`gettimeofday` of the host, not a monotonic timer.

	*	`(pii-time) -> us`

*	**`pii-host` / `pii-chmod`**: What the host is, its cpu, abi and os and
	how new it is, a word each; and a file's mode set.

	*	`(pii-host) -> str`

	*	`(pii-chmod path mode) -> 0 | -1`

*	**`pii-exit`**: Terminates the Virtual Processor node cleanly.

	*	`(pii-exit)`

*	**`pii-spawn`**: Starts another node, the same host program and boot
	image as this one, with the given command line arguments. Gives its
	process id, or -1.

	*	`(pii-spawn args) -> pid | -1`

*	**`pii-pid`**: The process id of this node.

	*	`(pii-pid) -> pid`

*	**`pii-alive`**: Is the process with this id running ?

	*	`(pii-alive pid) -> :nil | :t`

*	**`pii-cpus`**: The number of processors the machine has online.

	*	`(pii-cpus) -> num`

*	**`pii-memory`**: The physical memory of the machine, in bytes.

	*	`(pii-memory) -> bytes`

## System, Environment, and Utility Functions

File path management, environment introspection, and timing helpers. The host's
`os`, `cpu` and `abi`, and `folder-mode?`, are in `library_primitives.md`.

*	**`time-it`**: Times the execution of a body of expressions.

	*	`(time-it heading body ...)`

*	**`time-add`**: Adds the time a body takes to a running total for its
	heading, printing nothing, for code that runs too often to print each
	time, an inner loop. Gives back what the body gives.

	*	`(time-add heading body ...)`

*	**`time-report`**: Prints each heading's total from `time-add`, how
	many times it ran and the longest one time, the longest total first,
	then forgets them all.

	*	`(time-report)`

*	**`time-sum`**: Microseconds added to a heading's total, as `time-add`
	keeps it, for a time measured some other way.

	*	`(time-sum heading us)`

*	**`tenths`**: So many tenths as a number to one place, `(tenths 412)` is
	`"41.2"`. Short, a whole number has no `.0`.

	*	`(tenths n [short]) -> str`

*	**`time-as-clock`**: Seconds as a clock shows them, m:ss or h:mm:ss.

	*	`(time-as-clock seconds [hours padded]) -> str`

*	**`age`**: Returns the modification time of a file in seconds, 0 if it
	is not there.

	*	`(age path) -> 0 | seconds`

*	**`dir-list`**: The names in a folder of the host and the kind of each,
	`"f"` a file, `"d"` a folder, `"l"` a link to a file, two lists. Not `.`
	or `..`, nor a link to a folder. Two empty lists for a folder that is not
	there.

	*	`(dir-list path) -> (names kinds)`

*	**`path-dir` / `path-name` / `path-stem` / `path-ext`**: The parts of a
	path: its folders, its file's name, that less its extension, and the
	extension.

	*	`(path-dir path) -> str`

	*	`(path-name path) -> str`

	*	`(path-stem path) -> str`

	*	`(path-ext path) -> str`

*	**`path-to-file`**: Returns the enclosing directory path of the active
	source file.

	*	`(path-to-file) -> path`

*	**`path-to-absolute`**: Resolves relative paths against the current file.

	*	`(path-to-absolute target [current]) -> path`

*	**`path-to-relative`**: Converts an absolute file path into a relative path.

	*	`(path-to-relative target [current]) -> path`

*	**`import`**: Loads and evaluates a module within an environment.

	*	`(import module [env])`

*	**`import-from`**: Selectively imports symbols or classes from a module.

	*	`(import-from module [symbols classes])`

*	**`import-cmd`**: How a pipe starts a command, its file imported with a
	fault caught in its own task.

	*	`(import-cmd path)`

*	**`vp-compile`**: Within a compile env, the VP of each function of a
	source file.

	*	`(vp-compile file) -> ((name code) ...)`

*	**`lisp-systems`**: The system ids of the machines known, this one first.

	*	`(lisp-systems) -> systems`

*	**`type-to-size`**: Returns byte size for type specifiers.

	*	`(type-to-size sym) -> num`

*	**`time-in-seconds`**: Microseconds as seconds, a str with six places.

	*	`(time-in-seconds time) -> str`

*	**`lisp-nodes`**: The ids of the nodes known. With a system id, only
	those of that machine, with `:t`, only those of this one, which share its
	file system.

	*	`(lisp-nodes [system]) -> nodes`

*	**`system-id`**: The system id of this node, the same on every node of
	the machine. A `:nodeid` is `eql` to another, never to a plain str of
	the same bytes: `(cat (system-id))` is that.

	*	`(system-id) -> nodeid`

*	**`within-compile-env`**: Runs a compiler pass inside an isolated build
	environment.

	*	`(within-compile-env lambda)`