# Lisp Primitives

This document outlines the complete family groups of low-level Lisp primitives
and built-in functions in ChrysaLisp.

These components encompass both foreign function interfaces (FFI) to the Virtual
Processor (VP) core and foundational macros defined in `root.inc`.

## Core Evaluation and Special Forms

These are the fundamental evaluation primitives and special forms recognized by
the interpreter and macro expander.

*	**`ffi`**: Foreign Function Interface. Binds a Lisp symbol to an
	underlying Virtual Processor function implementation.

	*	`(ffi path [sym flags]) -> func`

*	**`lambda`**: Creates an anonymous function template executed in the
	caller's lexical environment.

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
	object, script, file, line and frame.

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

*	**`eval`**: Evaluates a form within a specified (or current) lexical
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

	*	`(static-qq form) -> `form`

*	**`static-qqp`**: Statically quasi-quotes a form with prebinding only.

	*	`(static-qqp form) -> `form`

*	**`read`**: Parses a single S-expression from an input stream.

	*	`(read stream [last_char]) -> :nil | (form next_char)`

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
	over a seq. The start and end not given are 0. No list of the numbers is made, this is what replaces
	`range`.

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

*	**`every`**: Tests if all items evaluate truthy.

	*	`(every lambda seq ...) -> :t | :nil`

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

*	**`lmatch?`**: Checks structural equality between lists.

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

	*	`(swap list idx1 idx2)`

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

*	**`pfind`**: Looks up a key, returning the value (for maps) or key (for sets).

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

## Numeric, Math, and Vector Operations

Arithmetic, bitwise math, trigonometry, and SIMD-like numerical vector operations.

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

*	**`log2` / `pow` / `align`**: Mathematical powers and alignment.

	*	`(log2 num) -> num`

	*	`(pow base exponent) -> integer`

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

*	**`nums-add` / `nums-sub` / `nums-mul` / `nums-div` / `nums-mod`**: Element-wise
	vector arithmetic.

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

*	**`str-to-num` / `str-to-double`**: String numeric parsing.

	*	`(str-to-num str) -> num | fixed`, as the reader reads a number:
		`"42"` an integer, `"2.5"` a `:fixed`, `"0x1F"` and `"0b11"` by
		their base, a word `0`

	*	`(str-to-double str) -> double`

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

*	**`save` / `load`**: File string serialization.

	*	`(save str path) -> str`

	*	`(load path) -> str`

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

*	**`byte-to-hex-str` / `short-to-hex-str` / `int-to-hex-str` / `long-to-hex-str`**:
	Hex string formatters.

	*	`(byte-to-hex-str num) -> str`

	*	`(short-to-hex-str num) -> str`

	*	`(int-to-hex-str num) -> str`

	*	`(long-to-hex-str num) -> str`

*	**`trim` / `trim-start` / `trim-end`**: Strips whitespace or character classes.

	*	`(trim str [cls]) -> str`

	*	`(trim-start str [cls]) -> str`

	*	`(trim-end str [cls]) -> str`

*	**`pad`** / **`rpad`**: Left-pads (for right-alignment) or right-pads (for left-alignment) a string or value to a specified width.

	*	`(pad form width [str]) -> str`

	*	`(rpad form width [str]) -> str`

*	**`get-ubyte` / `get-ushort` / `get-uint` / `get-long` / `get-double` / `get-byte` / `get-short` / `get-int`**:
	Typed memory getters from strings or objects.

	*	`(get-ubyte obj idx) -> num`

*	**`get-ushort-be` / `get-uint-be` / `get-short-be` / `get-int-be` / `get-long-be` / `get-double-be`**:
	The same of a file's or the net's bytes, the high byte first, at any
	place of them: the typed getters above are of memory at its natural
	alignment, these the `+type_*_be` fields of `(obj-get)`.

	*	`(get-short-be str idx) -> num`

*	**`get-str` / `get-cstr`**: Substring and null-terminated string getters.

	*	`(get-str obj idx bytes) -> str`

	*	`(get-cstr obj idx) -> str`

*	**`set-byte` / `set-short` / `set-int` / `set-long` / `set-double` / `set-str`**:
	Typed memory setters for strings or objects.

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

Lexical environment creation and variable manipulation.

*	**`defq` / `setq`**: Defines or mutates variables in the current lexical
	environment.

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

*	**`env`**: Creates an environment or returns the active lexical scope.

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

*	**`env-resize`**: Reallocates an environment hash map with new bucket counts.

	*	`(env-resize num [env]) -> env`

*	**`env-copy`**: Clones an environment.

	*	`(env-copy env num) -> env`

*	**`tolist`**: Converts an environment into a list of `(sym val)` bindings.

	*	`(tolist env) -> ((sym val) ...)`

*	**`let` / `let*`**: Parallel or sequential lexical variable binding scopes.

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

*	**`read-avail` / `stream-avail`**: Inspects available unread bytes in stream
	buffers.

	*	`(read-avail stream) -> :nil | num`

	*	`(stream-avail stream) -> num`

*	**`stream-flush`**: Flushes unwritten stream buffers to host sinks.

	*	`(stream-flush stream) -> stream`

*	**`stream-seek`**: Repositions the stream offset pointer.

	*	`(stream-seek stream offset whence) -> stream`

*	**`read-bits` / `write-bits`**: Bitfield stream I/O using a state tuple,
	a nums of two.

	*	`(read-bits stream (nums bit_pool bit_pool_size) num_bits) -> (data|-1)`

	*	`(write-bits stream (nums bit_pool bit_pool_size) data num_bits) -> stream`

*	**`fill-bits` / `copy-bits`**: Batch bitstream replication primitives.

	*	`(fill-bits stream (nums bit_pool bit_pool_size) data num_bits cnt) -> stream`

	*	`(copy-bits wstream rstream (nums wbit_pool wbit_pool_size) (nums rbit_pool rbit_pool_size) num_bits cnt) -> wstream`

*	**`flush-bits`**: Flushes partial bytes remaining in a bit pool to a stream.

	*	`(flush-bits stream (nums bit_pool bit_pool_size))`

*	**`load-stream`**: Reads a file directly into an active string-stream.

	*	`(load-stream path) -> :nil | stream`

*	**`read-ubyte` / `read-ushort` / `read-uint` / `read-byte` / `read-short` / `read-int` / `read-long`**:
	Typed binary stream getters.

	*	`(read-ubyte stream) -> num`

*	**`write-byte` / `write-short` / `write-int` / `write-long`**: Typed binary
	stream writers.

	*	`(write-long stream list|num) -> bytes`

*	**`read-ushort-be` / `read-uint-be` / `read-short-be` / `read-int-be` / `read-long-be` / `write-short-be` / `write-int-be` / `write-long-be`**:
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

*	**`raise` / `lower`**: Synchronizes object properties to/from local
	lexical variables.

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

Low-level memory offsets, structures, bitfields, and address references.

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

*	**`structure`**: Declares binary struct field offsets and types.

	*	`(structure name base [(type field ...)] ...)`

*	**`getf` / `setf`**: Accesses struct fields on objects by offset metadata.

	*	`(getf obj field [offset]) -> value`

	*	`(setf obj field value [offset]) -> obj`

*	**`getf->` / `setf->`**: Batch struct field readers and writers.

	*	`(getf-> obj field|(field offset) ...) -> (val ...)`

	*	`(setf-> obj (field val [offset]) ...) -> obj`

*	**`enums`**: Declares sequential enumeration constants.

	*	`(enums name base [(enum field ...)] ...)`

*	**`bits` / `bits?` / `bit-mask`**: Bitfield declarations and testing.

	*	`(bits name base [(bit field ...)] ...)`

	*	`(bits? val mask ...) -> :t | :nil`

	*	`(bit-mask mask ...) -> val`

## Mailbox, Networking, and Inter-Process Communication (IPC)

Location-transparent messaging using ephemeral `netid` addresses.

*	**`mail-mbox`**: Allocates an ephemeral mailbox `netid` on the local node.

	*	`(mail-mbox) -> netid`

*	**`mail-declare`**: Advertises a named service endpoint to the cluster.

	*	`(mail-declare mbox name info) -> entry`, the service there while
		the entry is held, forgotten when it is let go of

*	**`mail-nodes`**: Returns all active node IDs discovered on the network.

	*	`(mail-nodes) -> nodeids`

*	**`mail-enquire`**: Queries network nodes for services matching a prefix.

	*	`(mail-enquire prefix) -> netids`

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

*	**`mail-timeout`**: Schedules a timeout signal delivered to a mailbox.

	*	`(mail-timeout mbox ns id) -> mbox`

## Task and Kernel Management

Task concurrency, cooperative scheduling, and process spawning.

*	**`kernel-stats`**: Returns kernel telemetry `(task_count mem_total mem_avail max_stack idle_time mem_inuse)`.

	*	`(kernel-stats [flush]) -> (task_count mem_total mem_avail max_stack idle_time mem_inuse)`

*	**`load-path`**: Returns the object binary directory path.

	*	`(load-path) -> path`

*	**`task-flags`**: Returns the flag bitmask of the active task.

	*	`(task-flags) -> flags`

*	**`task-mbox`**: Returns the primary default mailbox `netid` of the active
	task.

	*	`(task-mbox) -> netid`

*	**`task-count`**: Adjusts or queries the task load bias on the current node.

	*	`(task-count bias) -> count`

*	**`task-sleep`**: Cooperatively suspends the task for a duration in
	microseconds (`0` yields execution).

	*	`(task-sleep usec)`

*	**`task-slice`**: Cooperatively yields execution if the time quantum has
	elapsed.

	*	`(task-slice)`

*	**`task-band`**: The band a task runs in, `:bot`, `:app` or
	`:background`. A task runs only when no task of a band before its own
	is ready, and the tasks of a band take turns: the kernel, the links,
	the GUI, then bots, then apps and background tasks, which share what is
	left by time. A bot is a task that works by itself for others, the
	Storage services, their tenders and gophers. A background task is work
	done ahead of need, a farm's children making a world a chunk at a time,
	Water's, Space's, Drive's and Flight's. With apps and background tasks
	both ready the background has 1 part in 5 of the node, the apps 4, by
	the time each turn took, `tk_background_shift` of `sys/task/class.inc`;
	with one waiting the other has all of it, and a band that has waited
	comes back with no time saved up. So an app's frames have the most of a
	node they share and the making is never starved: Water on one node 46
	to 60 frames a second while its reef is made, where it was 7 to 9, and
	under the emulator 9 to 10 with every chunk made in time, where a band
	strictly after the apps made half as many. The kernel's choice,
	`sys/kernel/class.vp`, and the charge of each turn in `:sys_task
	:defer`, of the clock it reads already for the slice. Bound in
	`sys/lisp.inc`.

	*	`(task-band :bot | :app | :background) -> :t`

*	**`task-breathe`**: `(task-slice)`, and for a bot, every 20ms,
	`+bot_work`, a rest of 1ms, `+bot_rest`, of all the bots of the node
	at once, if an app of the node is ready to run, so the apps have a
	turn. A bot gives way to its own band and those before it only, and
	one at work for a second held every app of its node for that second.

	*	`(task-breathe)`

*	**`task-mboxes`**: Allocates an array of `size` disposable mailboxes.

	*	`(task-mboxes size) -> ((task-mbox) [temp_mbox] ...)`

*	**`task-nodeid`**: Extracts the `node_id` component from a mailbox address.

	*	`(task-nodeid [mbox]) -> nodeid`

*	**`open-task`**: Dispatches a task launch request across the network.

	*	`(open-task task node mode key_num reply)`

*	**`open-child`**: Spawns a child task on the local node.

	*	`(open-child task mode) -> net_id`

*	**`open-remote`**: Spawns a task on a specific remote node.

	*	`(open-remote task node mode) -> net_id`

*	**`open-pipe`**: Spawns a pipeline of interconnected child tasks.

	*	`(open-pipe tasks [modes]) -> ([net_id | 0] ...)`

## Platform Implementation Interface (PII)

Direct host operating system primitives provided by the host engine.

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

*	**`pii-rename`**: A file given another name, a file of that name
	replaced, in one step on the one file system, so a reader finds the old
	or the new, never neither: write whole beside, then rename over. `:nil`
	on a host older than 4, the fourth word of `(pii-host)`.

	*	`(pii-rename path new_path) -> :t | :nil`

*	**`pii-fsync`**: What is written to a file made to reach the disk before
	it returns, so a file a commit wrote is there after a power cut too.
	`:nil` for a path not there, or on a host older than 5, the fourth word
	of `(pii-host)`.

	*	`(pii-fsync path) -> :t | :nil`

*	**`pii-post`**: A value mailed to a mailbox of this node by the kernel
	the next round of its loop, a long, as the host's own threads say a
	job is done: a ring in the host, `src/host/events.h`, that any thread
	posts to and the kernel takes each round, `pii_events`. A node asleep
	with nothing to run is woken by a post at once, the host's sleep waits
	on the ring: as near an interrupt from the host as there is. `:nil` if
	too many wait, the mailbox is another node's, or the host is older
	than 6.

	*	`(pii-post mbox value) -> :t | :nil`

*	**`host-new?`**: Is the host program of this node `n` or newer, the
	fourth word of `(pii-host)`. What each came in is a `+host_can` of
	`sys/pii/struct.inc`: `+host_can_kill`, `+host_can_tick`,
	`+host_can_rename`, `+host_can_fsync`, `+host_can_post`, for `pii_post`
	and `pii_events`, and `+host_can_audio`. What `(pii-kill)`,
	`(pii-rename)`, `(pii-fsync)`, `(pii-post)` and `(gpu-notify)` ask.

	*	`(host-new? n) -> :t | :nil`

*	**`pii-time`**: Reads the host high-resolution timer in microseconds.

	*	`(pii-time) -> us`


*	**`pii-host` / `pii-chmod`**: The host's name for itself; a file's mode
	set.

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

*	**`node-spawn`**: Starts more nodes on this machine, each linked by
	shared memory to this node and to each other. Gives their process ids.

	*	`(node-spawn [num kind script]) -> (pid ...)`

*	**`node-shape`**: The links of a network of a shape, `:full`, `:ring`,
	`:star`, `:tree`, `:mesh` or `:cube`, each a list of two node numbers.
	`cnt` is the number of nodes, the width of a mesh or a cube, and with
	none it is sized to the machine.

	*	`(node-shape shape [cnt]) -> (total pairs)`

*	**`node-net`**: Makes this node, alone, node 0 of a network of a shape,
	and waits till the nodes are seen. It is what the launch scripts have
	the first node run, `-t` and `-n`.

	*	`(node-net shape [cnt fronts kind script id sid]) -> (pid ...)`

*	**`node-nets`** / **`node-stop`**: The networks added to this machine's
	sessions by name, `(node-net)` with an `id`, and one stopped, all of its
	nodes, its links and the note of it. `nodes -s` and `nodes -x`. With a
	`sid`, 16 characters, the nodes of a `(node-net)` have that as their
	system id and not the machine's, they are a system of their own with
	one link from this node, `nodes -s -o`.

	*	`(node-nets) -> ((id shape total (pid ...) (link ...) file sid) ...)`

	*	`(node-stop id) -> :nil | num`

*	**`node-start`**: This node is node 0 of `total`, start the others,
	linked as `pairs` has them. Under the other three.

	*	`(node-start total pairs [fronts kind script net sid]) -> (pid ...)`

*	**`node-link`**: Starts a shared memory link on this node, the node at
	the other end starts one of the same name.

	*	`(node-link name) -> net_id`

*	**`node-auto`**: Sizes the network to this machine. Starts nodes till
	there are `per_cpu` for each processor, default 1, and no more than 32,
	and waits till they are seen.

	*	`(node-auto [per_cpu]) -> (pid ...)`

## System, Environment, and Utility Functions

File path management, environment introspection, and timing helpers.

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

	*	`(age path) -> 0 | time ns`


*	**`path-dir` / `path-name` / `path-stem` / `path-ext`**: The parts of a
	path: its folders, its file's name, that less its extension, and the
	extension.

	*	`(path-dir path) -> str`

	*	`(path-name path) -> str`

	*	`(path-stem path) -> str`

	*	`(path-ext path) -> str`

*	**`folder-mode?`**: Is a mode, as `pii-fstat` gives it, a folder's.

	*	`(folder-mode? mode) -> :nil | :t`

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

*	**`time-in-seconds`**: Formats a nanosecond duration as a decimal seconds
	string.

	*	`(time-in-seconds time) -> str`

*	**`lisp-nodes`**: Returns a list of active Lisp cluster node IDs.

	*	`(lisp-nodes [system]) -> nodes`

*	**`os` / `cpu` / `abi`**: Returns target host OS, CPU, and ABI symbols.

	*	`(os) -> sym`

	*	`(cpu) -> sym`

	*	`(abi) -> sym`

*	**`system-id`**: Returns the host machine unique system identifier node ID.

	*	`(system-id) -> nodeid`

*	**`within-compile-env`**: Runs a compiler pass inside an isolated build
	environment.

	*	`(within-compile-env lambda)`