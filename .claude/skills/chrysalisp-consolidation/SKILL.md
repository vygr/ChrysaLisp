---
name: chrysalisp-consolidation
display-name: ChrysaLisp Consolidation and Optimisation
description: Use when asked to review, consolidate or optimise a part of the ChrysaLisp tree — a library, a family of classes, an app's use of them — or when a piece of work turns up the same facility written twice, or code whose speed matters. The goal, the survey, the rules for what is shared and what is deleted, how a change is proved the same, where the time is found, and how the part that takes it is made VP.
---

# ChrysaLisp Consolidation and Optimisation Skill

## The Goal

**A thing is done once, and done well, and then shared and optimised.**

The user's words, 2026-12-13 and 14:

*	"A thing should be done once, and done well, and all should share it.
	If a general routine can't do all its uses efficiently, then it may be
	split into specialist methods or loops. But apps should not roll their
	own code for common ideas. VP optimisations target these common code
	libs, giving everyone the benefit of the extra performance."

*	"50,000 ft view, then consolidate all that is needed, and optimise the
	code to VP that takes most of the time."

So a run of this work has three parts, in this order:

1.	**The view from 50,000 ft.** All of the area read before any of it is
	changed, and what was found given to the user as a numbered list.

2.	**Consolidation.** Each facility that is in two places made one, in the
	library, and every user of it put on the one.

3.	**Optimisation.** What takes the time found by measuring, and that made
	fast: by not doing it, by doing it once, and then in VP.

The order matters. A thing made fast before it is made one is made fast
in one of its places. A thing made one before the area is read is made
one of two when there were five.

The general disciplines, the build, the tests and the commit are the
`chrysalisp`, `chrysalisp-dev-cycle` and `chrysalisp-tests` skills. This
skill is the method of the run itself.

## 1. The View From 50,000 Ft

*	**Read the whole area first.** Several readers at once, each a part of
	it and nothing else, read only: the library's Lisp, its VP, each family
	of classes, each app that uses it. Each gives back what it found with
	file and line.

*	**Check the leading claims yourself**, by reading or by `grep`, before
	any of it is given to the user. A reader's finding comes back as sure
	as its mistakes do.

*	**What is looked for**, and the survey's headings:

	*	**Faults.** A binding that trusts its arguments, a macro that
		evaluates one twice, two maps of one thing that can disagree.

	*	**Done twice.** A facility that is in A and in B. It is the
		facility that is counted, never the lines: a cross product in
		eleven places, the same eye matrix made by hand in five apps, two
		marchers, a craft built in two demos.

	*	**Unused.** What nothing calls, and what only its tests call.

	*	**To measure.** What looks slow, said as a guess and marked so.

	*	**Rule against practice.** Where the tree says one thing and does
		another.

*	**Give it numbered**, with an order to do it in, and wait for the
	user's marks. The numbers are how the items are spoken of for the rest
	of the run. A running record of the run is kept, each item as it is
	done, held back, or asked about.

*	**The order that has worked:** faults and the deletions agreed; the
	core facility the rest stand on; then each area that uses it; then
	what was measured.

## 2. Consolidation

### What Is Shared

*	**The library has it, the apps call it.** An app's own copy of a
	common idea is the thing being removed. An app keeps only what is its
	own: its numbers, its shapes, its game.

*	**Improve the core.** A speed-up goes into the shared primitive, so
	every user has it, not into the one caller that was measured.

*	**A general routine may be split** where it can not serve all its uses
	well: a specialist method beside the general one, both in the library.
	`curve-mixes` beside `curve-mix`, several curves at one place in one
	call.

*	**A library facility takes the app's own shape of data** by an option,
	rather than the app keeping a copy for its layout: `(mesh-morph fine
	coarse stride normal_at)`.

*	**`lib/` is by subject.** `lib/<subject>/` is what someone would go
	looking for: `media`, `physics`, `text`. A new file goes in the subject
	it is of, with a name that says what it is there, `nav/race_plan.inc`,
	not in a folder of its own for one app or one idea. 40 folders were
	made 27 on 2026-12-28, 21 of them not three months old.

*	**A second name for one thing goes.** `nav-far`, `graph-distance` and
	an app's `far-of` were each `vec-dist`.

### What Is Deleted

The user's rule: "if nobody uses a thing AND there is no logical reason
for the call being present, due to being redundant or superseded, then
we remove it."

*	Both halves. A thing nothing calls yet, that is a real part of its
	library's surface, stays. A thing made redundant by the work, its
	callers moved to the one, goes in the same commit, with its tests, its
	docs and its reference pages. `make docs` writes a page for each class
	there is and takes none away.

*	**A native keeps no Lisp twin.** The Lisp it replaced is the reference
	it is proved against, and then it is deleted.

### What Is The User's To Decide

Ask, with a recommendation, and carry on with what does not depend on
the answer:

*	A change of design: which of two systems the players are things of,
	whether a field is written as a shader.

*	A change of how a thing feels or looks: a bounce, a wobble, how a rock
	is lit. Build it, prove what can be proved, say plainly what is
	different, and name what is the user's to try.

*	A change of bits that others depend on. Ask what must be kept: "meshes
	need to be the same, deterministic, on the same machine, so edges of
	chunks line up" was the answer, not bit-equal across machines.

*	A measured gain that is small against a deep change. Give the figure
	and do not do it: the per-body state kept twice cost 4 to 7 percent of
	a step.

## 3. Proving A Change The Same

A consolidation changes where code is, not what it does. Each is proved,
by the strongest of these that fits, and the proof is what the commit
message says.

*	**The same bits on many inputs.** Old and new over thousands of cases
	at random, a digest of every answer, `(hash)` over their `str`. The
	random numbers of a seed, so it runs again the same. Code that asks for
	random numbers itself is given them of a seed too: `(env-push)`, then
	`(defq random (lambda (n) ...))`, before the `(import)` of it, as one put
	in after is not the one it calls. Run the old twice first: if it does
	not repeat itself, a difference says nothing.

*	**The same assembled code.** For a VP generator pulled out of two
	functions, `obj/vp/...` of both before and after, byte for byte.

*	**The same whole run.** A harness that runs a real thing to its end
	and prints every result exactly: three races of eight trained cars.

*	**Both side by side in the real app.** For a behaviour moved from an
	app's own code to the library's, keep the old beside the new on a
	hidden desktop and log each frame's answer of both: the ship met by
	the sweep where the app had looked round it, 764 frames, the same
	things, depths and ways. A probe goes into the clone only and comes
	out before anything is staged.

*	**A rule against the thing itself.** Where one part says what another
	can't do, a solver of a physical thing, play the thing at random and see
	that it never does what was said to be out of reach. Worlds' check for
	a lost try was wrong 6 times in 6,500 so, 2026-12-25, when every test of
	it passed, as those were of ways a level was made with. Run the old one
	beside it: if that is not caught, the play has no teeth.

*	**A frozen answer.** A count, a hash, in a test, where the old is gone.

*	**Where the bits may change,** by the user's word, say how much did:
	"of six meshes five have the corners they had and one is four
	triangles fewer of 25,660".

Traps met:

*	A check against somebody else's program is as good as what is fed to
	both. All of a small model's guesses were those of its published source,
	and both had been given the wrong numbers to guess from: it worked, and
	gave two thirds of what it should (2027-01-02). Where the result is one
	of quality, hold that too to what others get.

*	`eql` is the bits, `=` the value. A proof of a native is `eql`; a
	test of a value is `=`, of vectors `(every (const =) a b)`.

*	`(some! f '() 0 n)` tests nothing, the mode comes first: `(some! f
	'() :nil 0 n)`. A new assert is seen to fail before it is trusted.

*	A probe that can not be reached in a hidden run, an auto pilot that
	never touches a stone, proves nothing: prove it at the library, at
	random places, in its stead, and say which was done.

*	A native matches the Lisp to the sign of a 0 only if each sum is done
	as the Lisp's primitive does it. `nums-dot` of doubles sums from +0,
	so it never gives -0; the frame's `meet-dot` of `lib/physics/lisp.vp`
	starts at the first product and may. `(nums-scale v k)` is `v k`,
	not `0 + v k`, which makes a -0 +0. The order of the two numbers of
	one add or multiply never matters, the order of a run of adds does:
	`(+ a b c d)` is `((a + b) + c) + d`. `move-boxes`, 2026-12-18, was
	written so and was bit-identical at its first run: Armour's collapse
	of 1,175 bodies, 600 steps, the same hash.

## 4. Finding Where The Time Is

**Measure before a line is changed.** What was guessed slow in the
survey was wrong more often than right:

*	Six native calls a place were 0.12 microseconds of 1.8. The lookups of
	the circuit's fields beside them were 0.6. The call was made one and
	gained nothing; the fields read once gained a third.

*	"The marcher is slow" was the field, asked a place at a time in Lisp:
	229 ms of 335. The cube loop was 81.

*	"The reef arrives slowly" was not its march, 52 ms of 380, but its own
	field, already native, 3 microseconds a place, and most of that the
	same nine junctions of a cell worked out again for every place.

How:

*	**Time the stages apart**, each alone, in a scratch file, on one node:
	`(time-it)` round each, `(time-add)` and `(time-report)` for what runs
	often, the whole beside the sum.

*	**A part of a native field or shader apart**, `(shader-vp-func program
	'name)`, called from Lisp at many places, less the cost of the call.

*	**A/B by turns** for a figure to be believed: old and new in fresh
	sessions, one after the other, three times, every run on its side.

*	**A control that moves the code,** when a change to the boot image
	makes lines it does not touch slower. A few bytes added early in the
	image move every function after them, and on the Pi 4 and the x64
	that alone is 10 to 20% of a short path. Build the OLD code with the
	new code's extra bytes in it, run and thrown away, so the functions
	sit where the new build puts them, and time old, new and control by
	turns. Slower in the control by as much: position, not the change.
	56 bytes did it to `(pfind)` and `(case)` on the Pi 4, 2026-12-16.

*	**A clean copy of the same source,** when a figure is worse than the
	record and no change accounts for it. The tree a figure is taken in
	holds more than source: what its apps keep under `cache/`, what
	tests left in `tests/scratch`. Copy the source and `obj/` alone to
	`/tmp`, time the two by turns, and delete the copy. `make all
	platforms` was 0.14 seconds in a clone of 35,000 files and 0.08 in a
	copy of the same source, 2026-12-16: the make listed `cache/`,
	19,000 files, for source. It lists only `+source_roots` of
	`class/lisp/root.inc` since; a tool that looks for source takes its
	files by `(files-all-source)`, never `(files-all ".")`.

*	**Many keys, not one,** for a bench of a hash table. One name's time
	is its bucket's neighbours, and a change to the number of buckets
	gives it others: `(sym str)` of one name 18% slower on the Pi 4, of
	27,000 names the same.

*	**Count as well as time** where the cost is how often: what is worked
	out again for every place that is the same for the whole grid.

*	**The GPU by itself, seen from outside,** on the M4: `xcrun xctrace record
	--template 'Metal System Trace' --attach pid --time-limit 1500ms --output
	x.trace`, then `xctrace export --xpath` of the table `metal-gpu-intervals`,
	each piece of GPU work with its start, its length and its command buffer.
	It shows when the GPU has nothing to do, which no timer of ours does, and
	each kernel's own time when each is given as a list of its own. It gave
	twice what an hour of peeling a list had, 2027-01-02: that the same list
	run again and again was of numbers long gone wrong, and that a round had
	five waits. What is replayed must be real work, each go of its own.

*	**Count the draws of a frame** of a 3D app before anything of it is thought
	slow, `docs/ai_digest/render_farm.md`, "Count The Draws". Its physics was
	blamed first in Robots, and rightly, but the next 20 ms were 2,039 draws.
	And say which rung of the ladder a figure was taken at: rung 0 is all the
	sub-frames there are, not none.

*	**A kernel of a GPU is tried by itself, in seconds, not in the app in
	minutes:** a few lines of Swift that build Metal's text and time a chain
	of it, on buffers of the real size, as a small one sits in the GPU's
	cache and hides what reading costs. First of all one that only reads, the
	floor: near it nothing is to be had, far from it the time is arithmetic
	or idle cores. Five guesses at the real thing were wrong in a row, and
	the bench had it in two runs (2027-01-02). In a list of kernels one left
	out of the middle misleads: take them off the end, one at a time.

*	**Know what a figure stands for.** An app's loop may tick on time
	while the picture waits elsewhere: a measure of one does not clear
	the other.

## 5. Making It Fast

In this order, each measured before the next:

1.	**Do not do it.** The value read once and kept while what it is of is
	the same; the table made once for a grid, not for each place of it;
	the list every caller made for itself, kept in the one place.
	And what is made to be thrown away: count how many of a thing are made
	for one that is kept, and at which step it is known that one will not
	do. Two boards in three of Worlds' levels had no way through, known only
	once each was whole: asked as soon as the walls are up, with all that is
	still to come taken to help, `(board-open?)`, more than half of those go
	there, and never one that would have done. With a search that leaves
	out what can be no better, a place come to with less than before, the
	same levels in half the time, 2026-12-25. Two guesses before that, the
	tables of the search and its steps for nothing, were wrong, and shown to
	be by timing each. The levels of eight stacks were hashed before and
	after every step.
	And what is thrown away, ask what would have saved it: each kind of
	thing taken off a board that failed, and does it pass? Walls were the
	guess, and 10%; it was the traps, four times in five. Those that shut
	it taken off and the rest kept, `(make-passed)`, 24 boards made for one
	that will do were 10. Then a choice of the best of six was measured by
	what it gave, not by its time alone: of two, a tenth fewer switches.
	A change that alters no count at all has not run: look, before it is
	believed.

2.	**Do it in one call.** A loop of Lisp round a native, each call a
	place, made one call over all of them: a vector op over the column, a
	native given the list, a kernel run over the grid.
	A line tried on many boxes: kept in six columns and tried by whole
	vectors, no VP, a shot at a tower of 15,158 leaves went from 976 us to
	105, 2026-12-22, with the world's own cast asked first if any of it is
	in the way at all. A nest of them, `lib/nest/nest.inc`, tries only the
	few it is near: at one of 50,978, from 78 us to 39, 2026-12-29.

	**A question asked of every cell of a board** is one of whole vectors
	too: a `nums` with a 1 for yes and a 0 for no, `nums-mul` for and,
	`nums-max` for or, a table of the cell each way out goes to and
	`(nums-gather)` for what is next door, a stretch of n in line n such
	steps, and `(nums-keep)` for the cells it is true of, in their order.
	Worlds asked where a spring, a bridge, a slope, a furnace may go by a
	loop over the cells in a loop over the ways in a loop over how far:
	asked so, seven of its placers took a fifth of what they had,
	`(ways-hits)` `(path-straights)` of `apps/demos/worlds/make.inc`,
	2026-12-25. A random pick is made as it was, from a list in the same
	order, or it is another level: `(sort)` is a quicksort, not stable, so
	what it is given is to be in the very same order too.

	**Rules asked once for each thing, not at each step.** A search that
	asks the rules of the game at every state of every step, most of them
	the same as at the state before: what each step adds to the number of a
	state is a table, made by asking once a thing on the board, with a mark
	where it is not the same for all, `lib/nav/flood.inc`. Then the search
	is a loop over numbers, that can be a native, and the rules stay in Lisp.

3.	**Write it as a shader, for work that is all numbers at each of many
	places.** `lib/gpu/vp.inc` makes it native code on the CPU: a field,
	`lib/mesh/field.inc`. It stays readable and is the same on every CPU.

4.	**Write it in VP,** for what is left and is the library's:

	*	Write it in Lisp first, in the library, working and tested. That
		is the reference.

	*	The native makes each sum **in the order the Lisp made it**: the
		same adds in the same order, singles where the Lisp had singles.
		Read the natives the Lisp called, a dot's four running sums, an
		add-scaled's multiply then add, and do as they do.

	*	Run both over real and random inputs and compare **every byte**.
		The march's native gave the Lisp's floats to the bit in ten cases
		the first time it ran, because of the line above.

	*	Then the Lisp is deleted, and a test holds the native: its
		answers, and each thing its binding refuses.

	*	The `vp-assembler` rules of the `chrysalisp` skill: generators
		shared, not copied; the binding checks every argument, the method
		none; lint clean, its trashes as `trace -w` says.

5.	**Say what remains.** After each step, where the time is now. The
	next thing to do is read off that, not off the plan.

## 6. The Run, A Piece At A Time

*	One piece, proved, noted, committed, then the next. Never a batch of
	unrelated changes waiting on one test run.

*	All of it in the clone. On the M4, of what changed: `check`,
	`forward` and `brackets` over **every file changed, the shaders and
	the docs among them**, lint, its test modules, a hidden desktop run of
	each app touched. `tests/lib/text/tree.lisp` runs `check` over the
	whole tree and will fail on a doc.

*	The whole suite on the other machines, `chrysalisp-dev-cycle`, "The
	Whole Suite Runs On The Other Machines", while the next piece is
	begun; what was staged is what is committed.

*	**The real app is run after each piece, not the tests alone.** A test
	module loads the one file; the app loads all it uses. Two new names,
	`+edge_size` and `path-out`, were already another library's, and both
	went by every test of their own files. Look for each new name over the
	tree, `grep` for its `defun`, `enum` and `structure`, before it is kept.

*	**A line of `check` is put right before anything is run.** "shadow: last
	is taken as the function" was read as a matter of style and gone past:
	two demos of seven would not start.

*	With each piece, in its commit: the release note, the docs of the
	library and of each app, the skill if a rule was learnt, and the
	reference by `make docs`.

*	The commit message: what was in two places and is now in one, or what
	took the time and what it takes now; how it was proved, with the
	figures; what was run and where; what the user has not seen, and what
	is theirs to try.

*	A clean install checked before a batch is said ready to push,
	`chrysalisp-dev-cycle`, "Before Any Push".

*	When fix follows fix on one thing, stop, and set the rule with the
	user.
