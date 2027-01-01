# The Families of the Core

ChrysaLisp's core is one highly evolved toolkit, in the Whole Earth
Catalog's phrase: not a heap of functions, but families of them, each held
together by one rule, and the families leaning on each other. Know a
family's rule and the right call follows from it; know where the families
meet and a program uses the one native that does the work in place of a
loop that does it a piece at a time.

Underneath, it is one design. A small core of VP natives works on vectors,
a sequence and a range of it at a time: `slice`, `splice` and `cat`; the
five iterators `each!`, `map!`, `some!`, `reduce!` and `filter!`; `find`
and `rfind`; the class scanners `bskip` and `bfind`. `root.inc` gives the
standard forms of Lisp on top of them, mostly as macros that write one call
of a native: `reverse` is a `slice`, `insert` and `erase` are a `splice`,
`each` is an `each!` and `rsome` a `some!` given a range running
backwards. So the
familiar names cost what the native costs, every one of them works on
every kind of sequence, and every one speaks the same language of
positions. The families below are that core seen from each side.

This page is the map of how they mesh. It is not a list of the functions:
each one's own detail is in [lisp_primitives.md](lisp_primitives.md), and
the facts most often got wrong are in
[bedrock.md](../../.claude/skills/chrysalisp/bedrock.md). Each family here
gives its members, the rule they share, how it is layered, native under
Lisp, and the place it breaks its own pattern. Every example was run in the
REPL, and those in a `lisp` block run again as the Docs app shows the page,
their answer under them. The pages of `docs/lisp/` take each family a step
at a time: [iteration](../lisp/iteration.md),
[searching](../lisp/searching.md), [character classes](../lisp/charclass.md),
[collections](../lisp/collections.md), [classes](../lisp/classes.md) and
[conditionals](../lisp/conditionals.md).

## 1. Truth and Sameness

**The rule:** there is one false value, `:nil`, and one sameness, `eql`,
that every search, every key and every `case` stops on.

### Truth

*	Only `:nil` is false. `()`, `0` and `""` are all true: `(if (list) 1 2)`
	is `1`. `and` gives the first `:nil` or its last value, `or` the first
	that is not `:nil`: `(or :nil 0 5)` is `0`.

*	"Nothing found" is `:nil`, from `find`, `some`, `:find` of a map, `load`,
	`mail-read-timeout` and the rest. Ask the value itself. `:nil` is a
	symbol, a string of four characters, so `(nempty? (find ...))` says the
	opposite of what it seems to ask: `:t` when nothing is found, `:nil`
	when something is, a number not being a sequence with anything in it.
	`check` finds it.

### The Tests of Sameness

| Test | Takes | Asks |
|---|---|---|
| `eql` | two objects of any kind | a number by its bits, a string or symbol by its text, a vector by `:array`'s test (the same class and length, the same bits in every slot), anything else by being the same object |
| `=` | numbers only, any count | by value, IEEE for doubles; anything else is `wrong_types` |
| `nql` | two objects | `(not (eql a b))` |
| `/=` | numbers | of two, `(not (= a b))`; of more, all differ: `(/= 1 2 1)` is `:nil` |

```vdu
(eql "ab" (cat "a" "b"))	;:t, strings by their text
(eql 'abc (sym "abc"))		;:t, a symbol by its text too
(eql (list 1 2) (list 1 2))	;:t, written numbers are interned, the slots the same
(eql (list 7) (list (+ 3 4)))	;:nil, a computed 7 is another object
(eql (list "a") (list "a"))	;:nil, two strings, two objects in the slots
(eql (nums 1 2) (list 1 2))	;:nil, another class
(eql (Fmap 1) (Fmap 1))		;:nil, a map is only itself
(= 1 1.0)			;:nil, a :num and a :fixed, never coerced
```

```lisp
(list (eql (list 1 2) (list 1 2)) (eql (list "a") (list "a")) (eql (list 7) (list (+ 3 4))))
```

`eql` of a list compares what is in its slots, which are the addresses of
the objects. A list of references is the same as another only when it holds
the same objects; whether two such lists mean the same is left to the
program, and the usual answer is to compare what they print,
`(eql (str a) (str b))`.

### What Stops on `eql`

Choose the sameness and the family follows. Each of these uses `eql` as the
test that ends its search:

*	**`find` and `rfind`** are the native `some` and `rsome` of an `eql`:

| Call | Is | Gives |
|---|---|---|
| `(find x seq)` | `(some (# (if (eql %0 x) (!))) seq)` | the index of the first, `(find "b" "abcb")` `1` |
| `(rfind x seq)` | `(rsome (# (if (eql %0 x) (!))) seq)` | the index just past the last, `(rfind "b" "abcb")` `4` where `rsome` gives `3` |

	They speak `slice`'s indexes. `find` gives a start, the index of what
	it found; `rfind` gives an end, one past it, as `slice`'s end is one
	past the last it takes. So each cuts a sequence at once:
	`(slice "a/b/c" 0 (rfind "/" "a/b/c"))` is `a/b/`, the folder with its
	slash, and `(slice "a/b/c" (rfind "/" "a/b/c") -1)` is `c`. What they
	are given is the same: `find` a start to look on from, `rfind` an end
	to look back from before, either negative as `slice`'s are, `-1` the
	end. `(rfind "b" "abcb" -2)` is `2`, the `-2` the end that
	`(slice "abcb" 0 -2)`, `abc`, has.

```lisp
(list (slice "a/b/c" 0 (rfind "/" "a/b/c")) (slice "a/b/c" (rfind "/" "a/b/c") -1))
```

*	**One element.** `find` takes an element of the sequence: of a string,
	one character. `(find "bc" "abcd")` is `wrong_types`; a string in a
	string is `found?` or `substr`, family 4.

*	**`case`** compares its keys by `eql`: `(case 2.0 (2 :two) (:t :other))`
	is `:other`, a `:fixed` `2.0` is not the `:num` `2`.

*	**`merge`** adds what `find` does not find in the list:
	`(merge (list "a") (list (cat "a")))` is `("a")`.

*	**A key of a map or a set**, `Fmap`, `Fset` and the rest, is found by its
	`hash` then by `eql`: a string key by its text, `(. m :find (cat "k"
	"ey"))` finds `"key"`; a list key only by the very list, as the `hash` of
	a list is its address.

*	**`:intern`** of an `Fset` gives the one object for each text, so lists
	of interned strings compare by `eql` as lists of numbers do.

### Where It Breaks Its Pattern

`(eql (list 1 2) (list 1 2))` is `:t` but `(eql (list "a") (list "a"))` is
`:nil`: the same test, and it is the slots that differ. Numbers written in
the source are interned, one object each, while two strings, or two
computed numbers, are two objects, unless the number is interned by
`(num x)`, family 7. Nothing about lists is special; it is
always the slots.

## 2. The Sequence and Its Index Language

**The rule:** every sequence answers to one language of positions, and
everything that takes a position speaks it: negative indexes, and a range
that runs backwards.

### The Kinds

`type-of` gives a sequence's line of classes:

| Made by | `type-of` |
|---|---|
| `(list ...)` | `(:seq :array :list)` |
| `"..."`, `{...}` | `(:seq :str)` |
| `(nums ...)` | `(:seq :array :nums)` |
| `(fixeds ...)` | `(:seq :array :nums :fixeds)` |
| `(doubles ...)` | `(:seq :array :nums :fixeds :doubles)` |

A string is a `:seq` but not an `:array`: it is read and cut like the
rest, never grown in place, `(push "abc" "d")` is an error.

### The Index Language

*	A **start** is the index of the first element taken, an **end** one
	past the last. `(slice "abcdef" 1 3)` is `bc`.

*	A **negative** index counts from the end, `-1` being the end itself,
	the length: `(slice "abcdef" -3 -1)` is `ef`, `(slice "abcd" 0 -2)` is
	`abc`.

*	A **start past its end** walks backwards over the same elements:
	`(slice "abcd" 3 1)` is `cb`, `(slice "abcd" -1 0)` is `dcba`. Reversing
	costs nothing more than copying, and an iterator given such a range
	reverses without copying at all.

Every call that takes a position takes it so:

```lisp
(list (slice "abcdef" -1 -4) (map! (# %0) (list "abcdef") -2 -5) (elem-get (list 1 2 3 4 5 6) -3))
```

| Call | Takes | Example | Gives |
|---|---|---|---|
| `slice` | start, end | `(slice "abcdef" -1 -4)` | `fed` |
| `elem-get`, `elem-set` | an element's index | `(elem-get (list 1 2 3 4 5 6) -3)` | `5` |
| `find` | a start to look on from | `(find "e" "abcdef" -3)` | `4` |
| `rfind` | an end to look back from | `(rfind "b" "abcdef" -4)` | `2` |
| `each!` `map!` `some!` `reduce!` `filter!` | start, end | `(map! (# %0) (list "abcdef") -2 -5)` | `("e" "d" "c")` |
| `splice` | start, end pairs | `(splice "abcd" "XY" (nums -1 0 0 0 0 0))` | `dcba` |
| `bskip`, `bskipn` | a start | `(bskip "a" "aaab" 0)` | `3` |
| `rbskip`, `rbskipn` | an end | `(rbskip "a" "baaa" -1)` | `1` |

What comes back is in the same language. `find` and `bskip` give a start,
`rfind` and `rbskip` an end, so what one finds is cut by `slice` at once.
Inside an iterator `(!)` is the true index of the element whichever way it
walks: `(each! (lambda (_) (push o (!))) (list "abc") -1 0)` pushes `2 1 0`.

### Forgiving and Strict

Two ways in to an element, and they differ in what they do with one that
is not there:

| Forgiving, a native that gives `:nil` or `()` | Strict, an error |
|---|---|
| `(first s)` | `(elem-get s 0)` |
| `(second s)`, `(third s)` | `(elem-get s 1)`, `(elem-get s 2)` |
| `(last s)` | `(elem-get s -2)` |
| `(rest s)`, `(most s)` | `(slice s 1 -1)`, `(slice s 0 -2)` |
| `&optional` in a `bind` | `(bind '(a b) (list 1))`, `wrong_num_of_args` |

`(first (list))` is `:nil`, `(rest (list))` is `()`, and
`(elem-get (list 1 2) 5)` is `not_valid_index`. The forgiving ones are the
faster as well: `check` turns `(elem-get s 0)` into `(first s)` and the
rest of the left column. A `bind` takes the exact count unless the pattern
has `&optional` or `&rest`, and `&` skips one: `(bind '(a & c) (list 1 2
3))` binds `1` and `3`.

### Making and Changing

*	**Copies:** `slice` copies the slots, so what is in them is shared:
	push into an inner list of a slice and the original's changes. `copy`
	copies all the way down.

*	**Joins:** `cat` of sequences of one kind, `(cat "a" (list 1))` is
	`wrong_types`; `join` puts a separator between strings; `split` cuts at
	a class of characters and leaves out the empty pieces,
	`(split "a,b,,c" ",")` is `("a" "b" "c")`; `partition` cuts into runs of
	a length.

*	**`splice`** builds one sequence from two by pairs of start and end,
	taken from the first and the second in turn: one native call that
	inserts, `(splice "abcd" "XY" (nums 0 1 0 2 2 4))` is `aXYcd`; deletes,
	an empty pair from the second, `(splice "abcd" "" (nums 0 1 0 0 2 4))`
	is `acd`; and reverses, as each pair is in the index language.

*	**In place:** `push` and `elem-set` give back the sequence, `pop` the
	element it took; `clear` empties one, `cap` makes room before it is
	filled.

### One Rule, One Copy

`cat`, `slice`, `splice` and the `!` iterators are one machine seen from
four sides.

*	**One rule for an index.** Every position goes through
	`seq-elem-index` (`class/seq/class.inc`): a negative index is the
	length, plus the index, plus one. `slice`, `elem-get`, `find`, `rfind`
	and `splice` (`class/seq/lisp.vp`, `class/array/class.inc`) and the
	`!` iterators (`class/seq/lisp_pling.vp`) all read theirs by it, so
	they cannot disagree.

*	**One copy.** Every vector's `cat`, `slice` and `splice` copy by
	`array-copy` (`class/array/class.inc`), the copy every raw block goes
	by; a pair of `splice` whose end is before its start is copied
	backwards. A string, not an `:array`, has its own of each in
	`class/str/class.vp`, `:sys_mem :copy` and loops of bytes, read by the
	same rule of indexes.

*	**So each is the other with less said:**

| This | Is |
|---|---|
| `(cat "abc" "de")` | `(splice "abc" "de" (nums 0 -1 0 -1))`, `abcde` |
| `(slice "abcdef" 1 3)` | `(splice "abcdef" "" (nums 1 3))`, `bc` |
| `(slice "abcdef" -1 0)` | `(splice "abcdef" "" (nums -1 0))`, `fedcba` |
| `(map f (slice s 1 3))` | `(map! f (list s) 1 3)`, with no copy made |

```lisp
(list (splice "abc" "de" (nums 0 -1 0 -1)) (splice "abcdef" "" (nums -1 0)))
```

	`splice` is the general one: any number of ranges of two sequences,
	each either way, in one native call and one allocation. `cat` and
	`slice` are the common cases of it said shortly, and an iterator given
	a range is a `slice` that is walked, not made. Reach for the one that
	says the least: a range given to the iterator before a `slice` handed
	to it, which `check`'s `copy` finds; one `splice` before a `cat` of
	`slice`s.

### What `splice`'s Pairs Can Say

The pairs of `splice` are a small program for building a sequence: a run
of start and end, taken from the first and the second sequence in turn,
each in the index language, each either way. A pair of the second can be
an empty one, `0 0`, to take from the first twice running. With that, one
call and one allocation say what would otherwise be a loop:

| Pairs | Example | Gives |
|---|---|---|
| a range again and again | `(splice "ab" "" (nums 0 -1 0 0 0 -1 0 0 0 -1))` | `ababab` |
| two sequences interleaved | `(splice "abc" "xyz" (nums 0 1 0 1 1 2 1 2 2 3 2 3))` | `axbycz` |
| a sequence and its mirror | `(splice "abc" "abc" (nums 0 -1 -1 0))` | `abccba` |
| the mirror on its last | `(splice "abc" "" (nums 0 -1 0 0 -2 0))` | `abcba` |
| elements gathered in any order | `(splice "abcdef" "" (nums 4 5 0 0 0 1 0 0 3 4))` | `ead` |
| many ranges taken out at once | `(splice "a-b-c-d" "" (nums 0 1 0 0 2 3 0 0 4 5 0 0 6 7))` | `abcd` |
| each pair reversed | `(splice (list :a :b) (list :c :d) (nums -1 0 -1 0))` | `(:b :a :d :c)` |

```lisp
(list (splice "abc" "xyz" (nums 0 1 0 1 1 2 1 2 2 3 2 3)) (splice "abc" "abc" (nums 0 -1 -1 0)) (splice "abcdef" "" (nums 4 5 0 0 0 1 0 0 3 4)))
```

The pairs are a `:nums`, data like any other, so a program can work them
out and hand them over: every second character, its pairs made by `map`
and joined by `cat`,

```vdu
(splice "abcdefgh" "" (apply (const cat) (map (# (nums %0 (inc %0) 0 0)) (list 0 2 4 6))))	;aceg
```

or by the vector natives of family 6, a pattern and a step added:

```vdu
(splice "abcdef" "" (nums-add (nums 0 1 0 0 0 1 0 0 0 1 0 0) (nums 0 0 0 0 2 2 0 0 4 4 0 0)))	;ace
```

The text of a Docs page is made so. `parse-text` (`gui/md/lisp.inc`)
puts every span of one style of a line into tags in one `splice` of the
line and the tag string: for each match of `\*\*[^*]+\*\*` it pushes the
text before it from the line, the open tag from the tag string, the inside
of the match without its markers from the line, and the close tag from
the tag string, then the rest of the line:

```vdu
(defq line "a **b** c **dd** e" tag " <b> </b> " idxs (nums) x 0)
(each (lambda (((x1 x2))) (push idxs x x1 0 5 (+ x1 2) (- x2 2) 4 -1) (setq x x2))
	(matches line "\\*\\*[^*]+\\*\\*"))
(splice line tag (push idxs x -1))		;a  <b> b </b>  c  <b> dd </b>  e
```

and the styles one after another by `reduce!` over three sequences side
by side, the patterns, the tags and the markers' widths, the line the
value it carries.

The indexes come in pairs: an odd count is
`wrong_types`. As with `slice`, what is in the slots of a list is shared,
not copied.

### The Standard Forms Are Slices and Splices

The forms other Lisps give as functions of their own are, here, macros of
`root.inc` that each write one `slice` or one `splice`, and the trims
small functions that end in one:

| Form | Is | Example | Gives |
|---|---|---|---|
| `(reverse s)` | `(slice s -1 0)` | `(reverse "abcd")` | `dcba` |
| `(erase s b e)` | `(splice s s (nums 0 b e -1))` | `(erase "abcd" 1 3)` | `ad` |
| `(insert s p i)` | `(splice s i (nums 0 p 0 -1 p -1))` | `(insert "abcd" 2 "XY")` | `abXYcd` |
| `(replace s b e i)` | `(splice s i (nums 0 b 0 -1 e -1))` | `(replace "abcd" 1 3 "XY")` | `aXYd` |
| `(rotate s i j k)` | `(splice s s (nums 0 i j k i j k -1))` | `(rotate "abcdef" 1 3 5)` | `adebcf` |
| `(trim-start s [cls])` | a function: `(slice s (bskip cls s 0) -1)`, `cls` `" "` if not given | | |
| `(trim-end s [cls])` | a function: `(slice s 0 (rbskip cls s -1))` | | |

```lisp
(list (insert "abcd" 2 "XY") (erase "abcd" 1 3) (rotate "abcdef" 1 3 5) (macroexpand '(insert s 2 "XY")))
```

So each works on every kind of sequence, a string, a list or a vector,
each takes the index language, and each is one allocation and one copy
however much it moves. `(macroexpand '(insert s 2 "XY"))` shows it:
`(splice s "XY" (nums 0 2 0 -1 2 -1))`.

### Where It Breaks Its Pattern

`-1` is the end, a place between elements and not an element, so
`(elem-get s -1)` is `not_valid_index` and the last element is `-2`. An
element index and a range index are the one language; only an element
index can not be the end.


See also: [Sequence Indexing](sequence_indexing.md), [iteration](../lisp/iteration.md).

## 3. Iteration

**The rule:** five natives walk a list of sequences over a range, and
every iterator of Lisp is one of them, given a range or a mode.

### One Native Under Each Form

| Form | Is |
|---|---|
| `(each f s ...)` | `(each! f (list s ...))` |
| `(reach f s ...)` | `(each! f (list s ...) -1 0)` |
| `(map f s ...)` | `(map! f (list s ...))` |
| `(rmap f s ...)` | `(map! f (list s ...) -1 0)` |
| `(some f s ...)` | `(some! f (list s ...))` |
| `(rsome f s ...)` | `(some! f (list s ...) :nil -1 0)` |
| `(every f s ...)` | `(some! f (list s ...) :t)` |
| `(notany f s ...)` | `(not (some! f (list s ...)))` |
| `(reduce f s init)` | `(reduce! f (list s) init)` |
| `(rreduce f s init)` | `(reduce! f (list s) init -1 0)` |
| `(filter f s)` | `(filter! f s)` |
| `(rfilter f s)` | `(filter! f s -1 0)` |

`some!` has two modes: by `:nil` it stops at the first value that is not
`:nil`, by `:t` at the first that is. The range is the index language of
family 2, so every one of them walks backwards or over a part for nothing
more, and `(!)` is the true index of the element either way.

### Many Sequences at Once

`each`, `map`, `some`, `every`, `notany` and their reverses take any number
of sequences, of any kinds, and give the function an element of each,
stopping at the end of the shortest:

```lisp
(map (const cat) "abc" "de")
```

```vdu
(map (const cat) "abc" "de")		;("ad" "be")
(map (const list) (list 1 2 3) (nums 4 5 6))	;((1 4) (2 5) (3 6))
(map (const +) (nums 1 2) (nums 3 4) (nums 5 6))	;(9 12)
```

The function is given as many arguments as there are sequences. One that
takes any number is given as it is, `(const f)`, and walks as many
sequences as there are; a `(# ...)` takes exactly the `%n` it names, so
over two sequences it names `%0` and `%1`, even if it uses only one, and
`(# (+ %0 %1))` is a `+` of two.

### A Column at a Time

Every standard operator takes any number of arguments: `+ - * / %`, `min`
and `max`, `logand logior logxor`, and the compares, `= < <= > >= /=`, a
compare of many a chain, `(< 1 2 3)` rising, `(/= 1 2 3)` all different.
They are seldom written so, out of habit from languages whose operators
take two: `(<= 0 x 10)` is the within test, x from 0 to 10, in one call,
where `(and (<= 0 x) (<= x 10))` makes two and an `and`; `(+ a b c d)` is
one call, not `(+ (+ (+ a b) c) d)`; `(max a b c)` the largest of three;
`(= a b c)` all three the same.

```lisp
(list (<= 0 5 10) (<= 0 15 10) (+ 1 2 3 4) (max 3 9 4) (= 2 2 2) (/= 1 2 1))
```

Given the sequences as a list, `map!` and its kind take any number of
them, thousands, and give the function a column, the element at one index
of every one. So each operator folds across the sequences, where `reduce`
folds along one, as wide as there are sequences, with no loop and no
lambda.

A transpose by `list`, the columns of the rows:

```lisp
(map! (const list) '((1 2 3) (4 5 6) (7 8 9)))
```

The widest cell of each column of a table, by `max`:

```lisp
(map! (const max) (map (# (map (const length) %0)) '(("a" "bbb") ("cc" "d") ("eeee" "ff"))))
```

Where copies agree, column by column, by `=`, a scrub of mirrors:

```lisp
(map! (const =) '((1 2 3 4) (1 2 9 4) (1 2 3 4)))
```

RAID 5's parity: the `logxor` of a column of the bytes of N blocks is a
block of parity, and the `logxor` of the blocks left and the parity is a
block lost, made again:

```lisp
(defq blocks (map (# (map (const code) %0)) '("Hello, ChrysaLisp" "parity by map!..." "and a third block"))
	parity (map! (const logxor) blocks)
	again (map! (const logxor) (list (first blocks) (third blocks) parity)))
(apply (const cat) (map (const char) again))
```

RAID 10, striped and mirrored: the data dealt out over the stripes, a lost
stripe read from its mirror, and the stripes read back a column at a time
by `cat`. A column walk stops at the end of the shortest sequence, so the
data is padded to a whole number of stripes, as a RAID pads its last one;
without it the last column, part of one, is not read:

```lisp
(defq n 4 data "striped, mirrored, and read back a column at a time"
	data (cat data (pad "" (- (* n (/ (+ (length data) (dec n)) n)) (length data)) "."))
	stripes (map! (const list) '() 0 n))
(each (# (push (elem-get stripes (% (!) n)) %0)) data)
(defq mirrors (map (const copy) stripes))
(elem-set stripes 2 :nil)
(apply (const cat) (map! (const cat) (map (# (ifn %0 %1)) stripes mirrors)))
```

A column of N is made at each step and given to the operator; over 1000
elements, 10 sequences take 4 ns an element, 1000 sequences 7, 10000
sequences 13.

### What Each Gives

| Form | Gives |
|---|---|
| `each` | the function's last value |
| `map` | a list of the values; `map!` given a list pushes onto it, `(map! (# (* %0 2)) (list (list 1 2 3)) 0 -1 (list :x))` is `(:x 2 4 6)` |
| `some` | the first value not `:nil`, else `:nil` |
| `every` | `:nil` at the first `:nil`, else the last value, as `and` does: `(every (# (if (> %0 0) (* %0 10))) (list 1 2 3))` is `30` |
| `reduce` | the value carried; with no init, the first element and on from the second |
| `filter` | a list of the elements the function passes |

### The Same Walk Elsewhere

*	**`find` and `rfind`** are `some` and `rsome` of an `eql`, family 1.

*	**`lines!`** is a `some!` over the lines of a stream: the function
	gives `:nil` to go on, and the first value that is not `:nil` ends it.
	`(lines! (# (if (eql %0 "b") (!))) (string-stream "a\nb\nc\n"))` is `1`.

*	**A counted loop** is an iterator given no sequence, only its range:
	`(map! (const !) '() 3 7)` is `(3 4 5 6)`, `(map! (const !) '() 7 3)` is
	`(6 5 4 3)`, and `(reduce! (# (+ %0 (!))) '() 0 1 5)` is `10`. The
	function takes no element, as there is none, and `(!)` is the count.

*	**`sort`** takes the range too: `(sort (list 5 4 3 2 1) (const -) 1 4)`
	is `(5 2 3 4 1)`. Its compare by default is `cmp`, of strings; numbers
	are sorted by `(const -)`.

*	**The standard forms** of family 2 are the copying side of the same
	ranges.

### Where It Breaks Its Pattern

`reduce` and `filter` take one sequence, not many, and `filter!` takes the
sequence itself, not a list of them; `reduce!` takes many, as the others'
natives do, `(reduce! (lambda (acc a b) (cat acc a b)) (list (list "1" "2")
(list "x" "y")) ">")` is `>1x2y`. `reduce` of an empty sequence with no
init is `not_valid_index`: it begins at the second element.


See also: [Rocinante](rocinante.md), the five natives one by one.

## 4. Associations and the Lookup Cache

**The rule:** one association, a key to a value found by a slot the key
remembers, under variables, objects, maps, `case` and `bind`.

### The Kinds

Every association is a `:list` underneath, so a sequence as well:

| Made by | `type-of` | Holds |
|---|---|---|
| `(env)`, a function's scope, an object | `(:seq :array :list :hset :hmap)` | buckets of key and value, and a parent |
| `(pmap k v ...)` | `(:seq :array :list :pset :pmap)` | keys and values side by side, `(a 1 b 2)` |
| `(pset k ...)` | `(:seq :array :list :pset)` | keys |
| `(Fmap n)` | a Lisp class | a vector of `pmap`s, the bucket by `hash` |

### The Cache Under Them

A key is mostly a symbol, interned, so one object for each name and
compared by its address. Each symbol keeps a slot, `+str_hashslot`: the
place in a bucket where it was last found. A lookup tries that place
first, one load and one compare; only a miss scans the bucket, and puts
the place it found into the slot for next time (`:hmap :pfind`,
`class/hmap/class.vp`). The same slot serves a `pmap` and a `pset`. A key
that is not a symbol is compared by `eql`: a string by its text,
`(pfind (pmap "k" 1) (cat "k"))` is `1`, and `(pfind (pmap 2 :two) 2.0)` is
`:nil`.

### Variables Are Associations

| Call | Does |
|---|---|
| `(def env k v ...)` | puts the key in that environment, made or changed |
| `(set env k v ...)` | changes the key where it is bound, looking up through the parents; `symbol_not_bound` if nowhere |
| `(get k [env])` | the value, looking up through the parents; `:nil` if nowhere |
| `(def? k [env])` | the value if it is bound in that environment |
| `(undef env k ...)` | takes the key out |
| `defq`, `setq` | `def` and `set` of the environment the code runs in |

A function's call makes an environment, a child of the one it runs in,
and its `defq`s go into it and are gone when it returns; a `setq` reaches
up to the binding wherever it is. Scope is dynamic: what a function
finds is what its callers have bound.

### Choosing the Environment: `callback`

So a function a library is handed would see the library's own names, as
they are bound when it runs. `callback` runs it in another environment,
the caller's, given by `(penv)`. It is a native, an `apply` with the
environment changed for that one call, and fast enough to be the way it
is done:

```vdu
(defq secret :caller)
(defun lib-call (f x) (defq secret :library) (callback f (penv) x))
(defun lib-direct (f x) (defq secret :library) (f x))
(lib-call (lambda (x) (list x secret)) 1)	;(1 :caller)
(lib-direct (lambda (x) (list x secret)) 1)	;(1 :library)
```

```lisp
(defq cf_secret :caller)
(defun cf-lib-call (f x) (defq cf_secret :library) (callback f (penv) x))
(defun cf-lib-direct (f x) (defq cf_secret :library) (f x))
(list (cf-lib-call (lambda (x) (list x cf_secret)) 1) (cf-lib-direct (lambda (x) (list x cf_secret)) 1))
```

Every map and set calls back so from its `:each`, `Fmap`, `Fset`,
`Lmap`, `Lset`, `Xmap`, `Xset` and `Emap` (`lib/collections/`), and from
`:update` and `:memoize`; so do a tree node's `:each_node` and
`:walk_nodes` (`lib/collections/tree_node.inc`), and `pipe-run`'s function
(`lib/task/pipe.inc`). The cost is small, 15 to 20 ns on an M4 over
calling straight: a walk of 111 tree nodes that does nothing else takes
9.3 us, where it took 16.2 as an `eval` of a quasi-quoted `apply`.

### Closures That Are Not Closures: `env-push` and `env-pop`

There is no closure mechanism, and none is needed. The environment is
not hidden from the program: `env`, `env-push`, `env-pop`, `penv`, `def`
and `get` hand it over as an object like any other, to make, keep, push
and take apart. What other Lisps build closures for follows from that. A
function captures nothing, it sees what is bound where it runs; the state
a closure would hold is kept in an environment of its own, and that
environment is pushed while the function runs. Onslaught's
sprite components and Motion's figure components are made so: each is
`(env 1)` with its state as plain names and its `:update` function, and a
turn of it is a push, a call and a pop:

```vdu
(defun counter-update (step) (setq n (+ n step)) n)
(defun Counter () (def (defq that (env 1)) :update (const counter-update) 'n 0) that)
(defq c1 (Counter) c2 (Counter))
(defun turn (c) (defq r :nil) (env-push c) (setq r ((get :update c) 1)) (env-pop) r)
(list (turn c1) (turn c1) (turn c2) (turn c1))	;(1 2 1 3)
```

```lisp
(defun cf-counter-update (step) (setq n (+ n step)) n)
(defun cf-counter () (def (defq that (env 1)) :update (const cf-counter-update) 'n 0) that)
(defq cf_c1 (cf-counter) cf_c2 (cf-counter))
(defun cf-turn (c) (defq r :nil) (env-push c) (setq r ((get :update c) 1)) (env-pop) r)
(list (cf-turn cf_c1) (cf-turn cf_c1) (cf-turn cf_c2) (cf-turn cf_c1))
```

*	**One function, many states.** Every `Counter` shares the one
	`counter-update`; each keeps its own `n`. Onslaught's `MV` and Motion's
	`Tween` are this, `(env-push comp)` in a sprite's `:sp_update`
	(`apps/games/onslaught/sprite.inc`) and in `comp-turn`
	(`lib/motion/figure.inc`).

*	**Plain names.** While it is pushed the update reads and `setq`s `n` as
	any variable, through the lookup cache, and what it sets stays in the
	component for its next turn. A `defq` in the update goes in the call's
	own environment and is gone at its end.

*	**Linked where it runs, not where it was made.** `env-push` makes the
	environment's parent the one it is pushed in, and refuses one that has a
	parent already; `env-pop` takes the link away again. So the update sees
	the names of whoever runs it, as every function does, and the component
	can be run from anywhere.

*	**The trap:** between the push and the pop, a `defq` goes into the
	component, which is the current environment then. Name what is to come
	back before the push and `setq` it, as `turn` does and `comp-turn` does.

The Docs app holds one for the `lisp` blocks of its pages: `*handler_env*`,
made by `(env)` as the app starts (`apps/desktop/docs/app.lisp`), every
block evaluated in it, each inside a push and a pop of its own, so a
block's names never reach the app's, nor the next block's; only its
`*result*` is exported, to be shown.

The same pair, with no environment given, makes a module: `(env-push)` a
fresh one, what the module defines put in it, `(env-pop)` at its end, and
what is to be seen outside exported.

### Objects Are Associations

An object of a `defclass` is an environment: `(type-of o)` is
`(:seq :array :list :hset :hmap)` and its class is last of `(. o :type_of)`.
`(def this :x 1)` and `(get :x o)` are the same calls as for a variable,
through the same cache.

### `case` and `memoize` Are Associations

*	**`case`** is `pcase`: one `pmap` of its keys, made as it expands, and
	one `pfind` as it runs. `(case k (:a 1) (:b 2))` expands to
	`(eval (ifn (pfind (:a 1 :b 2) k) ':nil))`. A key is found by the
	`eql` of family 1.

*	**`memoize`** makes an `Fmap` or an `Lmap` as it expands and puts the
	object into the code: one cache for each place it is written.

### `bind` Is the Binding of a Call

`(bind pattern seq)` puts the names of a pattern into the environment
from a sequence. It is `:lisp :env_bind` (`class/lisp/env_bind.vp`), the
same native that binds the parameters of every lambda that is called: a
parameter list is a `bind` pattern, and a lambda called with the wrong
count says so as `(bind (param ...) seq) wrong_num_of_args`.

A call hands its parameters a list, the arguments. `bind` takes any
sequence: a string, a `:nums`, a `:fixeds`, a list of any of them, and a
pattern inside a pattern takes apart whatever kind of sequence its
element is. Nothing has to be made a list first: a string is taken apart
as it is, a vector of numbers as it is, each part of the kind it came
from.

A pattern is no language of its own: it is a list, nested as the data is
nested, of symbols and the `&` words. So it is data like any other, and a
program can make one as it runs, by `list`, `cat` or `map`, and hand it to
`bind`:

```vdu
(defq pat (list 'x (list 'y 'z)))
(bind pat (list 1 "yz"))				;x 1, y "y", z "z"
(defq names (map (# (sym (cat "f_" %0))) (list "a" "b" "c")))
(bind (cat names (list '&rest 'more)) (nums 1 2 3 4 5))
	;f_a 1, f_b 2, f_c 3, more (4 5)
```

And because a parameter list is the same pattern, all that a pattern can
be a lambda's can be too. A pattern made a `+name` is put into the code by
prebind, as any constant is; one made as the program runs becomes the
parameters of a lambda by `exec`, and that lambda is called, applied or
mapped as any other:

```vdu
(defq +pat ''(x (y &rest z)))
(defun take (s) (bind +pat s) (list x y z))
(take (list 1 "abc"))					;(1 "a" "bc")
(defq f (exec (list 'lambda (list 'a (list 'b 'c)) '(list a b c))))
(f 1 "bc")						;(1 "b" "c")
(apply f (list 2 (nums 3 4)))				;(2 3 4)
(map f (list 5 6) (list "pq" "rs"))			;((5 "p" "q") (6 "r" "s"))
```

```lisp
(defq cf_f (exec (list 'lambda (list 'a (list 'b 'c)) '(list a b c))))
(map cf_f (list 5 6) (list "pq" "rs"))
```

Its pattern words are the accessors of family 2, said as names:

| In a pattern | Binds | As |
|---|---|---|
| `(a b c)` | each element, the count exact | `(first s)` `(second s)` `(third s)` |
| `&optional b` | what is there, else `:nil` | the forgiving accessors |
| `&rest r` | the rest, of the sequence's kind | `(rest s)` |
| `&most m z` | all but the last, then the last | `(most s)`, `(last s)` |
| `&` | skips one | |
| `&ignore` | ends the pattern, what is left let be | |
| `((k v) n)` | inside an element, of any kind | a pattern of the element |

```vdu
(bind '(x y) "xy")				;x "x", y "y"
(bind '(& & k) "pqr")				;k "r"
(bind '(a &most m z) (list 1 2 3 4))		;a 1, m (2 3), z 4
(bind '((a b) (c &rest d) (e &most f g))
	(list (nums 1 2) "xyz" (fixeds 1.0 2.0 3.0 4.0)))
	;a 1, b 2, c "x", d "yz" a string,
	;e 1.0, f (2.0 3.0) a :fixeds, g 4.0
((lambda ((x y) (z &rest w)) (list x y z w)) "ab" (nums 1 2 3))
	;("a" "b" 1 (2 3)), the parameters a list, each taken apart as it is
```

```lisp
(bind '((a b) (c &rest d) (e &most f g)) (list (nums 1 2) "xyz" (fixeds 1.0 2.0 3.0 4.0)))
(list a b c d e f g)
```

### The Cache Taken All the Way: Prebind

What is bound before a form is read needs no lookup at all as it runs.
Prebind puts the value of each `+name` and the function of each call
into the code as it is read: the lookup cached so hard it is gone.
Family 7 says when that is so.

### Where It Breaks Its Pattern

A key that is not a symbol has no slot to remember: it is compared by
`eql` along its bucket. A list as a key of an `Fmap` is found only as the
very list, its `hash` being its address. And `set` of a name bound
nowhere is an error, where `def` makes it.


See also: [Closure or Not](closure_or_not.md), [Art of the Call](art_of_the_call.md), [Pmap and Case](case_for_pmap.md), [Keeping It Hot](keeping_it_hot.md).

## 5. Searching

**The rule:** what is looked for picks the tool, and every tool answers
in the index language, so what is found is cut by `slice` or rewritten by
`splice` at once.

### What Is Looked For

| Looked for | Call | Gives | Is |
|---|---|---|---|
| an element, by `eql` | `(find "b" "abc")`, `rfind` | `1`, a start; `rfind` an end | native |
| the first that passes a test | `(some (# (if (> %0 2) (!))) (nums 1 2 3))` | `2`, what the test gives | native `some!` |
| a character of a class | `(bfind "c" (char-class "a-z"))` | `2`, by a binary search of the class; `:nil` if not in it | native |
| the end of a run of a class | `(bskip (char-class "a-z") "abc12" 0)` | `3`, the start past the run; `bskipn` past a run of what is not in it | native |
| the start of a run, from the end | `(rbskip (char-class "0-9") "abc12" -1)` | `3`, an end, as `rfind` gives | native |
| a substring | `(found? "abcabc" "bc")`, `(substr "abcabc" "bc")` | `:t`; `(((1 3)) ((4 6)))`, every match | the `Regexp` engine, the text as it is |
| a pattern | `(match? "abc12" "[0-9]+")`, `(matches "a1b22" "[0-9]+")` | `:t`; `(((1 2)) ((3 5)))` | the `Regexp` engine |
| groups of a pattern | `(matches "key=val" "(\\w+)=(\\w+)")` | `(((0 7) (0 3) (4 7)))`, the whole then each group | the `Regexp` engine |
| a whole word | `(match? "the cat" "!cat!")` | `:t` | the `Regexp` engine |
| how a string begins or ends | `(starts-with "ab" "abc")`, `ends-with` | `:t`, the part first and the string after | native |

Each match of `substr` and `matches` is a list of spans, a span a start
and an end, the same shape from both, and a span is `slice`'s two
indexes, `(slice line x1 x2)`.

### Classes of Characters

`(char-class "a-e0-3")` is `0123abcde`: a string of the characters, ranges
spelt out, sorted, so `bfind` searches it by halves. A class is data, and
the scanners take any: `bskip`, `bskipn`, `rbskip` and `rbskipn` walk a
string while it is, or is not, in the class; `split` cuts at a class and
drops the empty pieces, `(split "a1b22c" (char-class "0-9"))` is
`("a" "b" "c")`; `trim` is a `slice` between where `bskip` and `rbskip`
stop. `char-class` itself is the families met: it `memoize`s, so each class
is made once; it interns what it makes in an `Fset`, so `(eql (list
(char-class "ab")) (list (char-class "ba")))` is `:t`, one object; and it
spells a range out by `(map! (# (char (!))) '() from to)`, an iterator
over no sequence at all, its range a counted loop.

### The Engines

There is one engine, `Regexp` (`lib/text/regexp.inc`): `:compile` a
pattern, `:literal` a text to be found as it is, each kept compiled in the
engine's `Fmap`s, `:search` for every match, `:match?` for whether there
is one. `found?` and `substr` are its `:literal`, `match?` and `matches`
its `:compile`, of the one engine made in `lib/text/searching.inc`.
`query` gives the compiled pattern a search wants by its words and modes:

| `(query pattern whole_words regexp ignore_case)` | Made by | Pattern |
|---|---|---|
| `(query "cat" :t :nil :nil)` | `:compile` | `!(cat)!` |
| `(query "c.t" :nil :t :nil)` | `:compile` | `c.t` |
| `(query "Cat" :nil :nil :t)` | `:literal` | `cat`, the text lowered by the caller |
| `(query "cat" :nil :nil :nil)` | `:literal` | `cat` |

`grep` (`cmd/grep.lisp`), the text buffer's find (`lib/text/buffer.inc`)
and the editor (`lib/text/edit.inc`) each search by `query`: one search,
however it is asked for.

```lisp
(list (matches "key=val" "(\\w+)=(\\w+)") (substr "abcabc" "bc") (char-class "a-e0-3"))
```

### Where It Breaks Its Pattern

`find` takes one element, so in a string one character: `(find "bc"
"abcd")` is `wrong_types`, and a string in a string is `found?`. An empty
pattern finds nothing, `(found? "abc" "")` is `:nil`. And `starts-with`
and `ends-with` take the part first, the string it is of after.


See also: [searching](../lisp/searching.md), [character classes](../lisp/charclass.md), [the Regexp system](regexp_system.md).

## 6. Numbers

**The rule:** every number knows its class, every operation is one name
for every class, and nothing is ever converted unless it is asked to be.

### The Kinds

| Written or made | `type-of` | Holds |
|---|---|---|
| `1` | `(:num)` | a 64 bit integer |
| `1.5` | `(:num :fixed)` | a fixed point number, 16 bits of fraction: `(logior 1.5)` is `98304` |
| `1.5d`, `1.5e3` | `(:num :fixed :double)` | an IEEE double |
| `1.5f` | `(:num :fixed :double :float)` | an IEEE float |

The line is of classes, the methods each takes from the one before, not
of sizes: a float is under a double and is half its size.

### One Name, Every Class

`+ - * / min max abs neg sqrt sin cos` and the rest are each one name,
and the class of what they are given picks the method:
`(+ 1.5 2.25)` is `3.75`, a fixed sum; `(/ 7 2)` is `3`, an integer one;
`(/ 7.0 2.0)` is `3.5`. A compare takes any count: `(< 1 2 3)` is `:t`,
`(< 1 3 2)` `:nil`.

### Never Coerced

*	Two kinds in one sum is `wrong_types`: `(+ 1 1.5)`.

*	A compare of two kinds compares what each holds: `(= 1 1.0)` is `:nil`,
	the `:num` holding 1 and the `:fixed` 65536; `(= 0 0.0)` is `:t` only
	because both hold 0.

*	A vector is built of what it is given: `(doubles 1.5 2.5)` holds the
	`:fixed`s' bits, not 1.5 and 2.5. Give it doubles, `(doubles 1.5d
	2.5d)`.

*	Converting is said, by the valves below: `n2i` to an integer, rounding
	down, `(n2i -2.75)` is `-3`; `n2q` to a `:fixed`; `n2d` to a double;
	`n2f` to a float.

*	A number prints as it is written, and is read back as the one it was:
	`(str 1.5d)` is `1.5d`, `(str 1.5f)` `1.5f`, and a `:fixed` has five
	places, `1.50000`.

### The Converters Are One-Way Valves

`n2i`, `n2q`, `n2d` and `n2f` each take a number of any kind and give one
kind: any number in, that number out. They were made so, a valve that
lets anything through one way and only one thing out, and it is what
makes a function polymorphic without asking what it was given. Make what
comes in the kind the function works in, at the door, and the rest of it
is written for that one kind:

```lisp
(defun mean (&rest xs)
	(/ (reduce (# (+ %0 (n2d %1))) xs 0d) (n2d (length xs))))
(n2q (mean 1 2.5 3.5f 1d))
```

That is `2.0`, of an integer, a `:fixed`, a float and a double. Over each
kind in turn, `3`, `1.5`, `2.5d`, `0.75f`: `n2i` gives `3 1 2 0`,
all `:num`; `n2q` `3.0 1.5 2.5 0.75`, all `:fixed`; `n2d` all doubles,
`n2f` all floats. No coercion happens behind the code's back, so the
valve is always where the code says.

### Constants Once

A number in the source is written as the kind it is, `60d`, `0.5f`, `1.5q`,
`1e9`, and is made the once, as it is read: the same one is the one
object wherever it is written, so it needs no `(const)`. `(n2d 60)` is not
written, and `(n2d 0.05)` is another number, the nearest `:fixed` to 0.05
made a double. What is worked out of constants is wrapped, `(const (/
+double_pi 180d))`, and is worked out as it is read, prebind's dictionary
again, family 7. One that means something has a `+name`. `check`'s `conv`
finds an `n2d`, `n2f`, `n2i` or `n2q` of a written number.

### Vectors of Numbers

`nums`, `fixeds`, `doubles` and `floats` are sequences, family 2, and the
vector natives are each one name over every kind, as `+` is:
`(nums-add (fixeds 1.5 2.0) (fixeds 0.25 0.5))` is `(1.75 2.5)`, added as
fixed point, and over `doubles` as doubles.

*	**Made, or in place.** The last vector is optional. Not given, a new
	one is made, of the kind of the first: `(nums-add (fixeds 1.0 2.0)
	(fixeds 0.5 0.5))` is a new `:fixeds`, `(1.5 2.5)`, and what it was
	given is as it was. Given, the answer goes into it and it comes back,
	nothing made; it may be one of what it is given, `(nums-add a a a)`
	doubles `a`. So the same call is a quick sum to read and a loop's step
	that allocates nothing, by one argument more.

*	**Whole vectors at once:** `nums-add`, `-sub`, `-mul`, `-div`, `-mod`,
	`-min`, `-max`, `-abs`, `-scale`, `-add-scaled`; `nums-sum` and
	`nums-dot` to one number, `(nums-dot (nums 1 2 3) (nums 4 5 6))` is
	`32`; `fixeds-floor`, `-ceil`, `-frac`; the `mat4x4-` products over
	doubles.

*	**Between kinds:** `(nums-convert (fixeds 1.5 2.5) (nums 0 0))` is
	`(1 2)`, into the vector given.

*	**As indexes:** a `:nums` is what `splice` takes its pairs as, family 2,
	so the vector natives compute the shape of a sequence.

### Bits

`logand`, `logior`, `logxor`, `lognot`, `<<`, `bitcnt`, `ntz`, `nlz` and
the rest work on the bits of any number. `>>` shifts in zeros, `>>>` keeps
the sign: `(>> -8 1)` is `9223372036854775804`, `(>>> -8 60)` is `-1`.

```lisp
(list (+ 1.5 2.25) (/ 7 2) (= 1 1.0) (= 0 0.0) (n2i -2.75) (nums-add (fixeds 1.5 2.0) (fixeds 0.25 0.5)) (str 1.5d))
```

### Where It Breaks Its Pattern

Only the class of a number says what it is: `1.0` and `1` look alike to
a reader and are two kinds, so a `=` of them is `:nil` and a `+` of them
an error. And `>>` is the shift that does not keep the sign.


See also: [Numerics](../lisp/numerics.md), the ladder of number kinds.

## 7. Names and When They Are Bound: the Dictionary

**The rule:** code is bound as it is read. The prebinder is a Forth
dictionary said in Lisp: each form, as it comes in, is made to hold
references to what its names mean at that moment, and those references
are what runs.

### Read, Expand, Prebind, Evaluate

The REPL takes one form at the top at a time, and does four things to it
before the next is read: reads it, expands its macros, prebinds it
(`class/lisp/lisp_prebind.vp`), and evaluates it. Prebind is where the
dictionary is: each name of a function that is bound now is replaced in
the code by the function itself, and each `+name` by its value.

### A Compactor, Not a Compiler

Neither a Forth nor ChrysaLisp compiles, in the sense of analysing a
program and translating it. A native code Forth reads a definition a word
at a time, finds each in its dictionary, and lays down what the word
says to lay down: a call to its code, or for a small word its code copied
in place, or for a number the number. An immediate word runs instead.
Nothing is worked out; references and copies of what is already in the
dictionary are put end to end. The definition is the source made
compact.

Prebind does the same to a form: each name is made the thing it names,
a call the function object, a `+name` its value laid in place, `const`
the value worked out, a macro run as it is met. What is left to run is a
structure of direct references, with no names in it to look up. The
evaluator walks that, as a Forth's inner loop walks its calls.

### The Forth Dictionary, in Lisp

| Forth | ChrysaLisp | Shown |
|---|---|---|
| the dictionary | the environment, its keys interned symbols | family 4 |
| a word compiled into a definition, its execution token laid in | a call prebound: the function object put in the code | `(defun g () :old) (defun f () (g))`, and `f` holds `g`'s lambda itself, the one object: `(eql (list (first (last f))) (list (get 'g)))` is `:t` |
| `CONSTANT` | a `+name`: its value put in the code | `(defq +k 5) (defun h () +k)` holds `5` |
| `[ ... ] LITERAL`, worked out as it compiles | `(const form)`: worked out as it is read | `(defun h () (const (* 6 7)))` holds `42` |
| an `IMMEDIATE` word, run as it compiles | a macro, run as it is expanded | family 2's standard forms |
| `I`, the index of the loop it is in | `(!)`, the index of the walk it is in | `(map (lambda (x) (!)) "abc")` is `(0 1 2)` |
| `DO ... LOOP`, a counted loop | an iterator over no sequence, given a range | `(map! (const !) '() 3 7)` is `(3 4 5 6)` |
| `J`, the index of the loop outside | the outer `(!)` named before going in | `(map (lambda (x) (defq j (!)) (map (lambda (y) (list j (!))) "ab")) "xy")` is `(((0 0) (0 1)) ((1 0) (1 1)))` |
| a word defined again: what was compiled before keeps the old one | `redefun`: what was read before keeps the old one | after `(redefun g () :new)`, `(f)` is still `:old`; an `f2` read after gives `:new` |
| a word not yet defined | a name not yet bound stays a name, looked up as it runs | `(defun a () (b))` before `b`: `a` holds `(b)`, and finds it when it runs |

The difference is the last: Forth stops, ChrysaLisp lets it be and pays
for a lookup each time. `forward` lists those calls; the cure is to move
the function up, so that it is in the dictionary before it is used.

```lisp
(defq +cf_k 5)
(defun cf-h () (list +cf_k (const (* 6 7))))
cf-h
```

### Why Everything Is Interned

A reference into a dictionary is an address, so each name must be one
object. A symbol is interned as it is made: `(eql (list 'abc) (list (sym
"abc")))` is `:t`, the slots holding the same object. So is a number
written in the source, `(eql (list 1000) (list 1000))` is `:t`, while two
strings of the same text are two objects. A number worked out as the
program runs is interned by `(num x)`, which gives the one object of that
value and that class, a double or a float as well as an integer; the one
table of them (`:num :intern`, `class/num/class.vp`) compares by `:num
:eql`, class and bits both, so `(num 65536)` stays a `:num` beside the
`:fixed` `1.0` whose bits it shares: `(eql (list (+ 3 4)) (list 7))` is `:nil`, `(eql (list (num (+ 3 4)))
(list 7))` is `:t`. The makers of constants do so for every number they
make, so what they lay into the code is the one reference too: the
offsets of `structure` and the arguments of `getf`, each value of `enums`,
each bit of `bits`, the mask of `bit-mask` and of `bits?`
(`lib/class/struct.inc`). A program's constants all compact down to single
numbers that never change. The single reference is what
prebind lays into the code, what family 4's slot cache is kept in, the
symbol itself, and what every key of an environment, and a symbol key of
a `pmap` or a `case`, is compared by: its address.

### The Order of Reading

*	A `+name` is constant only to the forms read after its own. The one
	that defines it must come first; read again once it is bound, `(defq
	+a 2)` is read as `(defq 1 2)`, `not_a_symbol`.

*	A call read after its function exists is bound to it for good: a later
	`redefun` does not reach it.

*	A module's environment goes at its `(env-pop)`, and with it every
	name in it that was not exported. A function it exports keeps what
	prebind laid into it, its calls and its `+name`s; a name of the
	module's it looks up as it runs is gone.

### Quoted Code Is Not Bound

Expand and prebind never go inside a `quote` or a `quasi-quote`: what is
quoted is data. So a lambda made by `eval` of a backquote holds its names
and its macros unbound, and a macro in it gives back its expansion as a
list when called. The tools that bind such code:

| Tool | Does |
|---|---|
| `(exec form)` | `(eval (macrobind form))`: expands and prebinds, then runs |
| `(static-q form)` | quotes the form expanded and prebound, as it is read |
| `(static-qq form)` | quasi-quotes it expanded and prebound |
| `(static-qqp form)` | quasi-quotes it prebound only |

`(exec `(lambda (a) (twice a)))` is `(lambda (a) (* 2 a))`, its `*` the
native itself; `eval` of the same gives a lambda whose call returns
`(* 2 3)`, not `6`.


See also: [Lisp Forth](lisp_forth.md), [Inner Thoughts](inner_thoughts.md).

## 8. Text and Conversion

**The rule:** text is a sequence of characters, a string or a symbol, and
a few small valves turn it into everything else and back: `str`, `sym`,
`read`, `str-to-num`, `char` and `code`.

### Two Ways to Write a String

`"..."` and `{...}` make the same class, `(:seq :str)`, with the same
escapes in both, `\n`, `\t`, `\\` and `\q` for a double quote; each can
hold the other's marks, `{"x"}` and `"{x}"`. On a command line, where the
terminal takes every `"`, it is written `{...}`.

### Symbols Are Strings

`(type-of 'abc)` is `(:seq :str :sym)`, and a keyword is one too:
`(type-of :key)` is the same. A symbol is a string that is interned,
`(eql (sym "abc") 'abc)` is `:t`, family 7's single reference. So it is
taken as text: `(length 'abc)` is `3`, `(first 'abc)` is `a`,
`(slice 'abcd 1 3)` and `(cat 'ab 'cd)` give `bc` and `abcd`. What they
give is a string, not a symbol, and not interned: a symbol cut or joined
is made a symbol again by `sym`, `(sym (slice :key 1 -1))` is the one
`key`.
`:nil` is a symbol of four characters, family 1.

### Text Out and In

| Valve | Way | Example | Gives |
|---|---|---|---|
| `str` | anything to its text, the printer | `(str "a" 1 :b)` | `a1:b` |
| | | `(str (list 1 "a" :b))` | `(1 "a" :b)`, readable again |
| `read` | text to the forms it says | `(read (string-stream {(1 "a" :b)}) (ascii-code " "))` | `((1 "a" :b) -1)`, the form and the character after it |
| `sym` | a string to its symbol | `(sym "abc")` | `abc`, the one object |
| `str-to-num` | text to a number, as the reader reads one | `(str-to-num "-0x1F")`, `"0b101"`, `"2.5"`, `"word"` | `-31`, `5`, a `:fixed` `2.5`, and `0`, not an error |

`str` and `read` are the two halves of one valve: what `str` prints of a
list `read` makes a list of again, so the printed form is the data said as
text, and comparing two lists by what they print, family 1, compares what
they hold.

### Characters and Bytes

`char` makes a string of a number's bytes and `code` reads them back, both
given a width, 1 by default, and `code` an index:

```vdu
(char 65)				;"A"
(char 0x4241 2)				;"AB", the low byte first
(code "xAB" 2 1)			;0x4241, two bytes from index 1
(char-be 0x4142 2)			;"AB", the high byte first
(code-be "AB" 2)			;0x4142
```

So a string is a buffer of bytes as well as of characters: a record is
made by `cat` of `char`s and read by `code` at its offsets, the
`structure`s of family 7 saying where. A file's header, a network packet
and a sound's samples are read so, little or big end first as the format
says. `num-to-utf8` makes the bytes of a character past 127,
`(num-to-utf8 0x263A)` is `☺`.

```lisp
(defq buf (cat (char 7 1) (char 0x0100 2) (char 0x12345678 4)))
(list (length buf) (code buf 1 0) (code buf 2 1) (code buf 4 3) (code-be (char-be 0x4142 2) 2))
```

### Fields: `structure`, `getf` and `setf`

A message is a string with a `structure` laid over its front: the fields
at fixed offsets, a payload after. `structure` (`lib/class/struct.inc`)
works out each field's offset, interned by `num`, family 7, and its type;
`getf` and `setf` are macros that write one `obj-get` or `obj-set`, the
natives that read and write the bytes of an object, at that offset past
the string's own header, `+str_data`, as that type:

```vdu
(structure +demo 0 (uint kind) (ushort port) (long stamp))
;+demo_kind 0, +demo_port 4, +demo_stamp 8, +demo_size 16, the long aligned
(macroexpand '(getf msg +demo_port))	;(obj-get msg 28 -5), the offset and type laid in
```

So `getf` is `code` said by name: `(getf msg +demo_port)` and
`(code msg 2 +demo_port)` read the same two bytes. `get-byte`, `get-ushort`,
`get-uint` and `get-long` are `obj-get` at an index, for a field with no
name. And the many-field forms are the iterators again: `setf->` is a
`reduce!` of `obj-set` over three lists side by side, the offsets, the
types and the values, the object the value it carries; `getf->` is a
`map!` of `obj-get` over two. Every service's requests are made so, the
lock service's `(setf-> (str-alloc +lock_history_size) (+lock_rpc_type
+lock_type_history))` among them, the mailbox for the answer put in by
`(mail-ask service request)`.

```lisp
(structure +demo 0 (uint kind) (ushort port) (long stamp))
(defq msg (setf-> (cat (str-alloc +demo_size) "payload") (+demo_kind 7) (+demo_port 3333) (+demo_stamp 123456789)))
(list (getf-> msg +demo_kind +demo_port +demo_stamp) (code msg 2 +demo_port) (slice msg +demo_size -1))
```

### The Rest of the Kit

`cmp` orders two strings, `-1`, `0` or `1`, and is `sort`'s compare;
`to-upper` and `to-lower`; `pad` and `rpad` to a width, `(pad 7 3 "0")` is
`007`; and the searching of family 5, `split`, `join`, `trim` and the
classes.

### Where It Breaks Its Pattern

`find` and `rfind` take a string by its exact class: a symbol is refused,
`(find "b" 'abc)` is `wrong_types`. What is asked of a symbol is mostly
how it begins or ends, and `starts-with` and `ends-with` take one and
compare in place, a word at a time, making nothing:
`(starts-with ":" :key)` is `:t`. For a search inside one, `(str 'abc)`.


See also: [Text Parsing](text_parsing.md).

## 9. Errors

**The rule:** an error is text about an object, and its parts; `throw`
makes one, `catch` hands its text and its parts to a handler, and the
truth of what the handler gives, family 1, decides: anything but `:nil`
ends it there, `:nil` sends it on.

### What an Error Says

```vdu
(catch (+ 1 "a") (progn (print %0) :t))
;Error: (+ num num ...) wrong_types ! Repl: ... file(line) Frame: :nil Obj: (1 "a")
(catch (throw "boom" 42) (progn (print %0) :t))
;Error: boom  Repl: ... file(line) Frame: :nil Obj: 42
```

| Part | Says |
|---|---|
| after `Error:` | what went wrong: a native's call as its signature and the error's name, `(elem-get seq idx) not_valid_index !`; a `throw`'s own text |
| `Repl:` | where it was read: the file and line of the form |
| `Frame:` | the calls it was inside, when the run keeps them, as the `tests` command can; `:nil` when it does not |
| `Obj:` | the object it was about, the arguments of a native's call, what a `throw` was given |

A native's errors are a fixed list, `deferror` in `class/error/class.inc`:
`not_a_function`, `not_a_list`, `not_a_number`, `not_a_sequence`,
`not_a_stream`, `not_a_string`, `not_a_symbol`, `not_an_environment`,
`not_valid_index`, `open_error`, `symbol_not_bound`, `wrong_num_of_args`,
`wrong_types`, `rebind_constant`, `task_aborted`. A `throw` says any text.

### `catch` and What the Handler Gives

`(catch form handler)` is the form's value if nothing goes wrong. If
something does, the handler runs in an environment of its own with the
error bound as `%0` to `%7`: `%0` the whole of its text, as a regexp's
`$0` is the whole of a match and `matches` gives the whole span first,
then its parts in the order the error holds them
(`class/lisp/lisp_catch.vp`):

| | Holds | `(+ 1 "a")` | `(throw "boom" 42)` |
|---|---|---|---|
| `%0` | the whole text | `Error: (+ num num ...) wrong_types ! Repl: ...` | `Error: boom  Repl: ...` |
| `%1` | the description | `"(+ num num ...)"`, the call's signature | `"boom"`, the throw's text |
| `%2` | the name | `"wrong_types"` | `:nil`, a throw has none |
| `%3` | the object, itself | `(1 "a")` | `42` |
| `%4` | the script, what `Repl:` shows | | |
| `%5` | the file | | |
| `%6` | the line, a number | | |
| `%7` | the frame | `:nil` if the run keeps none | |

They are names like any `%n`, so a function the handler calls sees them
too, scope being dynamic; and inside a `(# ...)` in the handler `%0` is
the lambda's, so name a part first, `(defq err %2)`, to reach it there.
And then:

*	**Not `:nil`:** that is the value of the `catch`, the error ended.
	`(catch (throw "boom" 42) :caught)` is `:caught`.

*	**`:nil`:** the error goes on up, to the next `catch` or out. So a
	handler can clean up and pass the error on in one: do what must be
	done, and give `:nil`. `with-lock` lets its lock go so,
	`(catch (progn ~body) (progn (lock-release-rpc ,k) :nil))`, and the
	error goes on as if nothing had caught it.

```lisp
(list (catch (throw "boom" 42) (if (eql %1 "boom") :caught))
	(catch (catch (+ 1 "a") :nil) (if (eql %2 "wrong_types") :passed_on))
	(catch (throw "x" (list 1 2)) (length %3))
	(catch (+ 1 2) :never))
```

### Matching an Error

Ask the part, not the text: `(eql %2 "wrong_types")` is the native's own
name, exactly, and `(eql %2 :nil)` a `throw`; `%1` is what the `throw`
said; `%3` the very object. Every error's text has `Error:`, `Repl:`,
`Frame:` and `Obj:` in it, so a search of `%0` for one of those finds
every error there is; a test's `assert-error` matches its text by the
error's own words.

### Where It Breaks Its Pattern

The handler's value is a truth, and only `:nil` is false: a handler whose
last form happens to give `:nil`, an `if` with no else that did not take,
or a `print`, which always gives `:nil`, passes the error on without
meaning to: `(catch (catch (throw "e" 0) (print "seen")) :outer)` prints
and is `:outer`. End a handler
that is to stop the error with what it is to give.


See also: [Exceptions](exceptions.md).

## The Bridges

The Whole Earth Catalog's toolkit held tools that made no sense alone,
until it was seen that each one joined two families of the others and
made them do a different job. The core has such tools. Taken by
themselves they look small or strange; their work is the join.

| Tool | Alone, it seems | It joins | So that | In the tree |
|---|---|---|---|---|
| `(!)` | an index nobody asked for | iteration and the index language | a walk knows where it is, either way, and can cut or `splice` there | `parse-text`'s pairs, `restore-quotes` (`gui/md/lisp.inc`) |
| `rfind`'s end | one past the match | searching and `slice` | what is found is cut at once, the folder of a path, the name after it | `path-name`, `path-dir` (`root.inc`) |
| `matches`' pairs | a regexp's start and end | searching and `splice` | every match of a line is rewritten in one call | `parse-text` |
| `splice`'s `:nums` | a list of numbers | the vector natives and the sequence | the shape of a sequence is computed as numbers are | `nums-add` of a pattern and a step |
| `reduce!` of `push` | a fold that only pushes | iteration and the stack | a tree is walked with no recursion, children pushed last first | `:each_node` (`lib/collections/tree_node.inc`) |
| `partition` | cuts into runs | sequences and `bind` | a flat `pmap` walked as pairs by `(lambda ((k v)) ...)` | `Fmap`'s `:each` (`lib/collections/fmap.inc`) |
| a pattern as a list | just data | lists and `bind` | destructuring made as the program runs, and lambdas of it by `exec` | family 4 |
| `env-push` of an environment | a scope pushed by hand | associations and functions | state of its own for a function, closures without closures | Onslaught's and Motion's components |
| `callback` | an `apply` in an environment given | functions and environments | a library's function runs in its caller's scope | every `:each` |
| `memoize` | a map in a macro | macros, prebind and associations | each place it is written has a cache of its own, made once | `shader-make` (`lib/gpu/shader.inc`) |
| `case` | a `cond` of keys | `eql` and a `pmap` | the branch found by one lookup, not a chain of tests | `pcase` (`root.inc`) |
| `char-class` | a string of letters | `memoize`, interning, the iterators and the scanners | a class made once, one object, binary searched by `bfind`, walked by `bskip`, cut at by `split` | `lib/text/charclass.inc` |
| an iterator over `'()` | an iterator with nothing to walk | the iterators and the index language | a counted loop either way, `(!)` the count | `char-class`'s ranges |
| `query` | three flags and a pattern | the two engines and every search | `grep`, find in a buffer and the editor are the one search | `cmd/grep.lisp`, `lib/text/edit.inc` |
| `num` | a number that gives back a number | the numbers and the dictionary | a number worked out as the program runs made the one object of its value, as the reader makes a written one | `structure`, `enums`, `bits`, `bit-mask` (`lib/class/struct.inc`) |
| `n2i` `n2q` `n2d` `n2f` | four casts | every kind of number and one function's code | any number in at the door, one kind on, so the function is polymorphic and written once | `mean`, family 6 |
| a vector native's last argument | an optional place for the answer | the vector natives and the heap | maths over whole vectors, frame after frame, that makes nothing, `(nums-add a a a)` | `lib/nn/model.inc`, `lib/physics/world.inc`, `lib/motion/morph.inc` |
| `char` and `code` with a width | a character and its number | text and numbers | a string is a buffer of bytes, a record made by `cat` and read at offsets, either end first | `lib/net/tls.inc`, `lib/crypto/x509.inc`, `lib/gpu/spirv.inc` |
| `structure` with `getf` and `setf` | a list of field names | `num`, `obj-get` and `obj-set`, and the bytes of a string | a message's fields read and written by name at offsets laid into the code, the payload a `slice` after them | every service's requests, `service/lock/app.inc` |
| `setf->`, `getf->` | many fields at once | the iterators and the fields | `reduce!` of `obj-set` and `map!` of `obj-get` over the offsets, types and values side by side | `lib/class/struct.inc` |
| `str` and `read` | the printer and the reader | text and every form | data said as text and back, so what a list prints is what it holds | family 1's compare by `str` |
| a handler's `:nil` | a handler that gives nothing | truth and errors | cleanup and rethrow in one handler, the lock let go and the error passed on | `with-lock` (`service/lock/app.inc`) |
| `+name` | a way of naming | the environment and the code | a value laid into the code as it is read, a Forth `CONSTANT` | every `+name` of the tree |
| `const` | a form run early | evaluation and reading | the value worked out once, as the code is read, the code holding the answer | the constants rule of `check` |
| `exec` | an `eval` with more to it | data and the dictionary | code made as the program runs is bound as if it had been read | lambdas of patterns, family 4 |

Every family adds its own to this table.
