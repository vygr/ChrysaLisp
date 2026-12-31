# The Regular Expression System: NFA-Based Pattern Matching

While ChrysaLisp emphasizes high-performance text parsing through simple binary
search primitives (`bfind`, `bskip`), it also provides a robust and efficient
Regular Expression engine. Implemented as the `Regexp` class, this system is
used for complex pattern matching, global search, and sophisticated text
transformations in tools like `grep`, `sed`, and the [`Editor`](../apps/editor.md) application.

## Architecture: The NFA Engine

The ChrysaLisp Regexp engine is a Non-deterministic Finite Automaton (NFA)
implementation. It prioritizes correctness and predictable performance over the
complex, backtracking-heavy engines found in many other environments.

The process follows a classic three-stage pipeline:

1. **Tokenization:** The pattern is broken into literals, operators, and
   character classes.

2. **Postfix Conversion:** The tokens are rearranged into postfix notation
   (Reverse Polish Notation) to handle operator precedence correctly.

3. **Compilation:** The postfix expression is compiled into a list of NFA
   instructions (meta-data), which represents the state machine.

```image
docs/diagrams/regexp_pipeline.cwb
```

### NFA Instructions

The tokenizer's `:lit`, `:wild`, `:class` and `:assert` tokens are not
instructions; `compile` turns each into one. The compiled graph is a list
of elements, each its kind, `lib/text/regexp_ops.inc`, then what that kind
takes:

* `(+rx_in class)`: Take a character of a `char-class`, a literal being a
  class of one character, and `(+rx_out class)` one not in it.

* `(+rx_any)`: Take any character.

* `(+rx_split offset1 [offset2])`: Take no character, a split or a jump to
  the elements at those offsets, used for loops, branches and quantifiers.

* `(+rx_bol which)`, `(+rx_eol)`, `(+rx_word edge)`: An anchor, `^` (start, of
  the text, `+rx_text`, or of any line, `+rx_line`), `$` (end of the text or of
  a line), or an edge of a word, passed only where it holds.

The edges of a word are of two kinds. `!` is ChrysaLisp's, `+rx_edge_whole`:
an end of the text, or a character either side that is no part of a Lisp name,
so `my-name` is one word. It is what whole words are found by, the Editor's
and `grep -w`. `\b` and `\B`, `+rx_edge_is` and `+rx_edge_not`, are what other
regexps have, between a `\w` and what is not one, so `my-name` is two.

Inside brackets an escape is what it is outside, `[ \t]`, `[\w.-]`, `[^\s,]`,
but `\b`, a backspace. A `]` is of the class if it is first, a `-` if it is
first, last or beside a class.

A pattern compiled for `lines` is to find the lines of a text of many that
match, the text searched as one, `(lines-matching)`. Its `^` is of any line,
and no test of it takes a line feed: `.` is a class not of one, a `[^...]` has
one added and a class that had one is without it. A line has no line feed in
it, so each is matched as it would be alone, and no match goes over its end.

* `(+rx_open slot)` and `(+rx_close slot)`: A group's start and end, noting
  the position in that slot of the way's trace.

### The Run: A Native Over A Program

The graph is made a program, four longs an element, a class as its place in
a list of classes, and the run is one VP function of `lib/text/lisp.vp`,
`regexp-search`, which finds the leftmost match from a place of the text in
one pass. At each place a match may begin a thread of it starts, behind
every thread already running. Each step every thread is tested against the
character in order, and every way on from one that passes is followed to
the tests it reaches, the threads of the next step, once each a step. A way
that reaches the end of the program is a match: every thread behind it is
let go, those of later places too, so the match is the leftmost, and of the
ways from its start the last found. Each way carries where its match began
and its own trace of the groups, so a way tried and given up leaves nothing
in another's. The program is data, kept with the pattern and gone with the
task: nothing is assembled for a pattern, and no file is made of one.

Where a match may begin is worked out as the pattern compiles: every way
out of the start that takes no character, to the tests it reaches, their
classes together. While no thread is running, the run passes over every
place not in that set, and only a pattern that may begin with any
character, or take none, starts a thread at every place.

The native is given the text, the compiled pattern whole, and a mode, and
gives back what the method does: mode 0, `:match?`, `:t` or `:nil` from one
run; mode 1, `:search`, every match, each the leftmost from the end of the
last, an empty one at the end only if none ended there, each match the list
of its groups, each group a nums of its start and end. Nothing of a match is
made in Lisp, and the compiled pattern is checked by the native as it is
taken, each part of its class.

### Tiers: The Cheapest Way To Run A Pattern

The compiler chooses how a pattern is run, and what is found is the same
whichever runs it:

* **A plain literal**, nothing but characters, `defun` or `\(defq`, runs no
  program at all: the native finds its first byte and compares the rest, in
  registers, with no thread, the leftmost place it is the match and group 0
  the match. `found?`, `substr` and a plain `query` are such a literal,
  `:literal` the text escaped, one engine for plain text and patterns.

* **A chain**, `chain` in `lib/text/regexp.inc`, a pattern of tests each once
  or repeated, asserts and groups' edges, no alternative and no group
  repeated, where each test that chooses how many it takes is followed by
  what makes its longest count the only one that can match: a test it shares
  no character with, `[0-9]+\.`, `\w+-`, `[^a-z]+[a-z]`, or the end; `$` only
  after one that takes no line feed, a word's edge only after one that takes
  only a word's characters, and at least one. Such a pattern never needs a
  way taken back, so it runs as steps in turn, `rx-chain` in
  `lib/text/lisp.vp`: a run of a class by one skip, a literal
  of two or more characters compared, a test of one character, an assert, a
  group's edge noted, from each place the first set allows, the first place
  every step passes the match. A lazy repeat before a character it can not
  take takes as many as the greedy one, and one at the end takes fewest. A
  run that is the first thing a try takes, and fails, fails the same from any
  place inside it, so the next try starts past it.

* **Words**, `plain-words`, a pattern that is one plain text or another,
  `foo|bar|bat`, no group in it. `rx-words` looks up each character among
  the words' first and the next among their second, a bit a word, and only
  where a word has both is any compared, in their order, so the first given
  is the match as it is of the program. Past eight the bits are shared.

* **The program**, the one pass above, for the rest. What every match of it
  holds, the longest run of characters at the top of the pattern each taken
  at least once, `lock` of `.*lock`, `_` of `(\w+)_(\d+)`, none of an
  alternative at the top, `required-literal`, is looked for first, in
  registers, and a text or a line without it is not run at all.

* **Its own native code**, `(regexp-native meta)` of
  `lib/text/regexp_make.inc`, for a pattern of any of these but a plain
  literal that is to be run over much text. At any place in a text the
  threads there could be are one of a few sets, and the next character takes
  each to another, so every set is worked out before any text is looked at,
  `(regexp-states)` of `lib/text/regexp_states.inc`, each a state. Two
  machines are made: one from the place on, its threads in the order they are
  preferred, that stops at the end of the leftmost match, and one from that
  end back, that finds its start. What an assert asks of the character before
  is part of a state, and what it asks of the next is settled as that is
  read, so all of them work. Characters no class tells apart are one kind.

  `(rx-walk)` of `lib/text/regexp_scan.inc` writes both as one VP function:
  a state is a label, the next character's kind looked up in the one table,
  and a few compares and branches to the state it goes to. The kinds are
  numbered so that those that begin no match are together, and the branches
  are laid out for the small letters and the space to take the fewest. No
  state is ever gone back from, so a text is walked the once on, and a match
  the once back, whatever the pattern. The groups, if it has any, are found
  by the tier it would have been, from the start found.

  The function is kept in `obj/<cpu>/<abi>/lib/text/jit/`, named by a hash
  of the pattern's program and of what writes it, so patterns that come to
  the same program share one, and one no longer wanted may just be deleted.
  Making it takes some 3 to 17 ms, and to find it again 0.1, so it is asked
  for, not done by `:compile`: `grep` does after a MB. A pattern of more than
  `+states_most` states or `+rows_most` rows, `(a|b)*a` and eight more of
  `(a|b)` say, is left to its tier.

A class is a table to the native, `class-table`, a byte for each character
there is, made as the pattern is compiled: a test is one load. It was a
binary search of the class, a call a character. The texts of a chain's
literals are in the list of classes after those, and have none. `\w+-\w+-\w+` of a line went
from 313 ns to 166 on an M4, `(eql|nql) ` from 294 to 246.

A tier that runs no threads keeps its match in the native's frame and makes
no work. `^\S+`, a pattern `pipe.inc` once used, `\(defq [a-z_]+ ` and
`\w+-\w+-\w+` are chains; `(eql|nql)` and `.*lock` run the program.

`:search_lines` gives the matches of every line of a list as `:search` gives
them, in one call: `regexp-lines` makes the program's work once and runs
each line in turn, a list for each line of its matches. A buffer's find, the
Editor's and the `edit` command's, is one such call for all the lines it has
not searched since they changed, so a script over many files pays no Lisp
for a line with no match.

## Quantifiers: Greedy and Lazy

ChrysaLisp supports both greedy (matching as much as possible) and lazy
(matching as little as possible) quantifiers.

* **Greedy:** `*` (zero or more), `+` (one or more), `?` (zero or one).

* **Lazy:** `*?`, `+?`, `??`.

The lazy behavior is achieved by the order of offsets in the `+rx_split`
instructions during compilation. By swapping the priority of the loop vs. the
exit branch in the NFA, the engine naturally finds the shortest or longest
match.

## Submatches and Capture Groups

Capture groups `(...)` are supported and automatically tracked during the
search. The results of a match include not just the full match bounds, but a
list of all submatches (capture groups).

```vdu
(. regexp :search "2026-02-10" "(\\d+)-(\\d+)-(\\d+)")
; Returns a list of matches, each containing:
; ((0 10) (0 4) (5 7) (8 10)) 
;  ^full  ^$1   ^$2   ^$3
```

Every group of the pattern is in each match, in the order its `(` is written.
A group that took no part in the match is `(-1 -1)`: an optional group that was
skipped, or one in an alternative not taken. Each way the engine tries keeps its
own record of the groups, so a way tried and given up leaves nothing in the one
that matches, and a group inside a repeat is the last time it matched.

```vdu
(. regexp :search "c" "(a)?c")
; (((0 1) (-1 -1)))
```

These submatches are essential for the `replace-regex` functionality, where they
can be referenced in the replacement string as `$0`, `$1`, etc. A `$n` of a
group that took no part puts nothing in the replacement.

## Global Integration: `searching.inc`

For convenience, the Regexp functionality is wrapped in a set of global
functions in `lib/text/searching.inc`. These functions manage a global `Regexp`
instance (`+regexp`) and provide a simplified API:

* **`match? (text pattern)`**: Returns `:t` if the pattern matches anywhere.

* **`matches (text pattern)`**: Returns a list of all matches (including
  submatches).

* **`replace-regex (text pattern replacement)`**: Performs global search and
  replace.

### Optimized Replacement: The `splice` Primitive

Regexp replacement in ChrysaLisp is extremely efficient. The system
pre-compiles the replacement string into a "template" and then uses the
built-in `splice` primitive to perform the entire transformation in a
single, atomic operation. This avoids repeated string allocations and
copying.

## Performance Considerations

The engine includes several optimizations:

1. **Fast Path Scanning:** The places a match may begin, the pattern's first
   set, are passed over by one skip by its table, and a plain literal or a
   chain runs no threads at all, the tiers above.

2. **Meta-Data Caching:** Compiled NFA objects are cached in an `Fmap` keyed by
   the pattern string, so a pattern is compiled once. The engine is one for a
   node, all its tasks share it, so it keeps `+metas_kept` patterns, 256, and
   then starts again: a pattern in use is held by what uses it. A pattern is
   some 1.5 KB, and 256 bytes for each class its native looks up.

3. **Graph Element Caching:** During compilation, individual NFA segments are
   memoized to reduce object churn and memory usage.

By combining the theoretical elegance of NFAs with the practical speed of
ChrysaLisp's string primitives, the Regexp system provides a powerful tool for
complex text processing that remains consistent with the system's overall
performance goals.
