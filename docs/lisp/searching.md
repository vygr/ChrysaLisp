# Text search and regular expressions

ChrysaLisp has one engine for text searching, plain text and regular
expressions alike, the `Regexp` class, `lib/text/regexp.inc`. You can use it
directly, but it is normally used through a set of functions, and a query
built from your requirements, `lib/text/searching.inc`.

`:compile` makes a regular expression ready to run, `:literal` makes a text
to be found as it is, and `:match?`, `:search` and `:search_lines` run
either. What they make is kept, by the pattern or the text, so each is made
once.

The syntax for regular expressions is similar to that used in the VIM text
editor. Escape shortcuts are provided for many common character classes. Please
refer to the [`grep` command reference documentation](../reference/commands.md) for the complete list.

## Provided matching and searching functions

To ask the question if a pattern is present within a string you use the
`(match? str pattern) -> :nil | :t` or `(found? str text) -> :nil | :t`
functions. The former is for regular expressions, the latter for plain text,
every character of it itself.

```lisp
(found? "abc xyz qwe" "xyz")
```

```lisp
(match? "abc xyz qwe" "xyz|abc")
```

```lisp
(found? "1 + 1 = 2" "+")
```

If you wish to obtain a list of all the matches and sub matches, within a
string, then use the `(matches str pattern) -> slices` and `(substr str
text) -> slices` functions.

```lisp
(substr "abc xyz qwe abc" "abc")
```

And likewise for regular expressions:

```lisp
(matches "abc xyz 123 abc" "[x-z]+|[0-9]+")
```

Matches do not overlap: each is looked for from the end of the last.

```lisp
(substr "aaaa" "aa")
```

An empty text is never found by `found?` or `substr`, while an empty regular
expression matches, taking nothing, at every place.

```lisp
(list (found? "abc" "") (matches "ab" ""))
```

Within regular expression patterns placing brackets around an expression will
return the sub matches along with the main match.

```lisp
(matches "abc xyz 123 abc 567" "(\\d+)\\D+(\\d+)")
```

There can also be more than one match within a search.

```lisp
(matches "abc xyz 123 abc 567 xyz 123 abc 567" "(\\d+)\\D+(\\d+)")
```

Every group of the pattern is in each match, in the order its `(` is
written, and a group that took no part in the match is `(-1 -1)`.

```lisp
(matches "c" "(a)?c")
```

The results are slice indices that you can use to retrieve the resulting
substrings or matches from the original string.

For example, the `forward` command, `(work)` function:

```file
cmd/forward.lisp "defun work" ""
```

## Building a query

Often, you won't know whether the pattern is a regular expression or not. For
example, in the `Editor`, toggles are provided for search features, whole
words, regular expression, etc.

You can use the `(query pattern whole_words regexp ignore_case) -> (meta
pattern)` function and let it build you the correct query to use: the
pattern made ready, a regular expression compiled, whole words a plain
pattern escaped and compiled with its word edges, plain text as it is. Give
the meta to `match?`, `matches` or `matches-lines` in place of a pattern.
With `ignore_case` the pattern is lowered, and the caller lowers the text it
searches.

```lisp
(matches "a cat in concat" (first (query "cat" :t :nil :nil)))
```

Here, in the [`Docs`](../apps/docs.md) app find down action, you can see that it passes the search
settings into the query function and uses the returned meta data to
perform the search.

```file
apps/desktop/docs/search.inc "action-find-down" ""
```

## The lines of a text that match

To find which lines of a file match, do not look at each: a line at a time is
a call a line, and most of the time goes there. Give `query` its fifth
argument, `lines`, and `(lines-matching text meta)` searches a text of many
lines as one, and gives where each line that matches starts and ends.

```lisp
(defq lines_text "one cat\ntwo dogs\nthree cats")
(map (lambda ((start end)) (slice lines_text start end))
	(partition (lines-matching lines_text (first (query "^t.*s$" :nil :t :nil :t))) 2))
```

`(read-lines stream size)` gives the next whole lines of a stream, some
`size` bytes of them, to search so. `grep` does, and finds a text in 50MB of
1.7 million lines in 34 ms on an M4, where a line at a time took 577, and one
of five names in the same time, where it took 837.

## Greedy and lazy operators in regular expressions

The regular expression wildcard repeat operators, `*`, `+` and `?`, are what
is known as greedy. This means they will return the longest match that they
can. For example, here this search finds everything between the furthest
separated `-`.

```lisp
(matches "the -dog sat- on -the cat-" "-(.+)-")
```

Each has a lazy form, `*?`, `+?` and `??`, that returns the shortest match it
can instead.

```lisp
(matches "the -dog sat- on -the cat-" "-(.+?)-")
```

Sometimes in these scenarios, you can use a combination of matches in order to
achieve what you desire. This example is from the pipe command line splitting
function. It wants to split a string on the pipe symbols, but not if they are
within quoted arguments, so it uses a combination of finding all the quotes,
and then only splitting where the pipe matches are not within pairs of these.

```file
lib/task/pipe.inc "pipe-split" ""
```

## How the engine works

```image
docs/diagrams/regexp_pipeline.cwb
```

### Compiling a pattern

`:compile` takes a pattern through three stages, all Lisp, once for each
pattern, the result kept in the engine's cache by the pattern:

1. `tokenize` breaks it into characters, classes, any character, asserts
   (`^`, `$` and `!`, a whole word's edge), brackets and operators, putting
   in the joins between them.

2. `postfix` puts those in postfix order, so each operator follows what it
   works on.

3. `compile` makes a graph of elements, each its kind and what it takes,
   `lib/text/regexp_ops.inc`: a test of a character, in a class, not in it,
   or any; a split, the ways on from it, which are how `|`, `*`, `+` and `?`
   are made, a lazy one its ways the other way round; an assert; and a
   group's start and end, its slot.

The whole pattern is made group 0, and for whole words the word edges go
outside it, so they hold of the pattern as a whole. Here is the graph of
`a(b|c)*d`:

```image
docs/diagrams/regexp_graph.cwb
```

```lisp
(matches "ad abd abcbd" "a(b|c)*d")
```

A group inside a repeat is the last time it matched, and every group is
there, `(-1 -1)` if it took no part:

```lisp
(list (matches "abcbd" "a(b|c)*d") (matches "ad" "a(b|c)*d"))
```

What is made is opaque to every user of it, the compiled pattern a list
that only the engine's methods and its natives open. It holds the natives
that run it, `regexp-search` and `regexp-lines` of `lib/text/lisp.vp`,
found when a pattern is first compiled, and so each pattern is run by the
same native code, its program data: nothing is assembled for a pattern.

### Where a match may begin

From the graph the compiler works out the pattern's first set: every way
out of its start that takes no character, across splits, groups and
asserts, to the tests it reaches, their classes together. The run passes
over every place not in that set by one native `bskipn` or `bskip`, a
class of one character by a compare a byte, and tries a match only where
one may begin. A pattern that may begin with any character, or take none,
is tried at every place. `(eql|nql) ` may begin only with an `e` or an `n`,
so only those places are tried:

```lisp
(matches "a nql b eql c" "(eql|nql) ")
```

### Choosing how to run it

The compiler then chooses the cheapest way to run the pattern, its tier;
what is found is the same whichever runs it:

* **A plain literal**, a pattern of nothing but characters, `defun` or
  `\(defq`, and every text given to `:literal`, runs no program at all: the
  native finds its first byte and compares the rest, in registers.

* **A chain**, a pattern of tests each once or repeated, asserts and
  groups, no alternative and no group repeated, where each repeat is
  followed by something it shares no character with, or the end:
  `^\S+`, `\(defq [a-z_]+ `, `[0-9]+\.[0-9]+`, `\w+-\w+`. The longest
  count of each repeat is then the only one that can match, so no way is
  ever taken back: the steps run in turn, a run of a class by one native
  skip, a literal compared, a group's edge noted. A lazy repeat before such
  a test takes as many as a greedy one, and one at the end takes fewest. A
  run that is the first a try takes, and fails, fails the same from any
  place inside it, so the next try starts past it.

* **The program**, for every other pattern, an alternative `(eql|nql)` or
  `.*lock`: the graph made numbers, four an element, run in one pass of the
  text by the native, below. If every match of it holds a run of
  characters, `lock` of `.*lock`, `_` of `(\w+)_(\d+)`, a text without that
  run is passed over by a compare in registers and never run.

A plain literal, from a pattern or from `found?`:

```lisp
(list (substr "(defq a 1) (defq b 2)" "(defq") (matches "(defq a 1)" "\\(defq"))
```

Chains: a number with its part after the point a group, a lazy repeat
before a character it can not take, and a run of word characters that
fails at its end, passed over whole:

```lisp
(list (matches "x12.5 y3.25 7." "[0-9]+\\.([0-9]+)")
	(matches "aab ab b" "a+?b")
	(matches "ab-cd-ef gh ij-kl" "\\w+-\\w+-\\w+"))
```

The program, and what every match of it holds, looked for first:

```lisp
(list (matches "a lock b" ".*lock") (match? "a b" ".*lock")
	(matches "x_1 y z_22" "(\\w+)_(\\d+)"))
```

### The one pass

The program runs every way through the pattern at once, a thread each.
At each place a match may begin a thread starts, behind every thread
already running. Each step every thread is tested against the character
in order, and every way on from one that passes is followed, through
splits, asserts and groups, to the tests it reaches: the threads of the
next step, each element at most once a step. A way that reaches the end
of the program is a match, and every thread behind it is let go, those of
later places too, so the match is the leftmost, and of the ways from its
start the one the operators prefer, greedy or lazy. Each thread carries
where its match began and its own record of the groups' edges, so a way
tried and given up leaves nothing in another's. The time grows with the
text and never more, with no backtracking to go wrong on a pattern like
`.*lock`. The numbers in the boxes are the elements of `(ab|ac)`:

```image
docs/diagrams/regexp_threads.cwb
```

```lisp
(matches "xac xab" "ab|ac")
```

Of the ways from one start the one the operators prefer is the match:
`a|ab` tries `a` first, and a greedy repeat its longest before a lazy
one's shortest:

```lisp
(list (matches "ab" "a|ab") (matches "ab" "ab|a")
	(matches "<a><b>" "<.*>") (matches "<a><b>" "<.*?>"))
```

### What comes back

The natives make the results themselves: `:match?` is `:t` or `:nil`,
`:search` every match, each the leftmost from the end of the last, as a
list of its groups, each a nums of its start and end; an empty match at
the end of the text only if no match ended there. `:search_lines` gives the
matches of every line of a list in one call, the program's work made once:
a buffer's find, the Editor's and the `edit` command's, is one such call
for all the lines not searched since they changed.

```lisp
(. (Regexp) :search_lines '("a defun" "" "defun defun") "defun")
```

An empty match is found once at each place, and at the end only if no
match ended there:

```lisp
(list (matches "ab" "x*") (matches "ab" "b*"))
```

## What runs fastest

So where you can, write the text you know, or classes that do not overlap
what follows them, rather than `.` or an alternative. To search many lines,
`:search_lines` searches them all in one call. And compile a pattern once,
`(. regexp :compile pattern)`, or build a `query`, and give the engine its
meta in a loop, rather than the pattern each time.
