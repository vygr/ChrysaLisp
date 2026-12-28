# The Tests Are Assurance

A test module is in the business of assurance: it holds a source file to all
that file is to do. The unit tests are run with the `tests` command, what
they find is kept, and a module is run again only when the assurance it gives
has gone. Three words, Chris's, 2026-12-23, and they are not the same thing:

* **Dependency.** A file depends on every file it names.

* **Assurance.** A module gives it, to a file, or to several.

* **Coverage.** A file has it, if a module assures it and has passed since
  the file last changed.

A change to a file voids its coverage. The modules that assure it are run,
and when they pass it is covered again, so nothing else that depends on it
has any reason to run: it is as a proof, what is proven once is not proven
again by all that relies on it. This is less than a proof, but the tree of
what is to be done again is the same.

A file that no module assures has nothing to say it still holds. A change to
it runs every module that depends on it.

```code
tests
Modules: 268, 1 run, 267 as they were
```

So the test of a change is the test of the file that was changed, whatever is
built on that file. `tests -a` puts all of it aside and does it all again.

```image
docs/diagrams/test_cache.cwb
```

## What A Module Assures

The name says it. `tests/` is laid out as the tree is, and a module has the
name of what it assures:

* `tests/lib/math/bsp.lisp` assures `lib/math/bsp.inc`. A name is of
  every file there is of that name, `.inc` `.vp` `.lisp` and `.shader`, as
  they are the parts of one thing.

* `tests/class/pmap.lisp` has the name of a folder, and assures the
  files in `class/pmap/`, not those of a folder in it.

* `tests/class/lisp/root_traps.lisp` assures `class/lisp/root.inc`. What
  comes after a `_` is a part of the same, so a file can have several
  modules. The longest name there is a file of is the one, so `service/source/app_impl`
  is of `app_impl` and not a part of `app`.

* A module that does hold another file to all it is to do says so, in a line
  of its own: `;assures lib/crypto/hkdf class/fixed`. A name there that is of
  no file is a failure of the run.

A file with no module is not covered. Nothing has to be said for that to be
so. A module can also be the one word `:t`, and its file is taken as covered
with nothing to hold it to, or the one word `:nil`, which is as no module.
Every source file a module depends on is to have the one or the other: with
neither, a change to it runs all that depends on it. `tests -u` lists those
that have none, and `tca` says so of a file it is given.

The rest, `tests/system/` and `tests/solo/`, are of the system as a whole and
assure no one file, unless a line of theirs says so. They run when they, or a file with no
coverage that they depend on, change. `tests/release/` runs with `-a` alone.

## How Good The Coverage Is

That is not asked here. Whether a module gets to every path and edge of its
file is what a tool for the analysis of coverage would say, and what it says
is how to make the module better. A module that misses a fault is a module to
improve, never a reason to run others.

It can be wrong: a file changed, its own module changed with it, and what was
built on the way it used to be is not run. `tests -a`, before a release, is
what finds that.

`tca path ...`, test coverage analysis, `cmd/tca.lisp`, is a first look at it:
which of a file's public functions, macros, classes and methods are called in
a check, an `(assert-eq)` or its like or a `(test-cases)`, which its modules
only use outside of one, which are only reached by way of another, and which
are not tested at all. The call is what says what is tested, nothing is named
twice. What is public is what a
module exports, of a file that exports nothing all at its top level, and of a
program its `main`. It reads the source and runs nothing, so it says a test
uses a function, not that every path in it is taken. It has no part in what
`tests` runs.

## What A Module Stands On

Itself, the files it assures, and what it depends on that is not covered:

* Every file it imports or includes, and every file they do.

* Every file any of those names, a shader, a data file, an app or a service
  it starts, wherever a line with a string on it has a word that is the path
  of a file.

* Every command any of them runs, `cmd/<name>.lisp`, where a string starts
  with the name of a command, or has one after a `|`, on a line that runs a
  command line. A file that runs one it holds in a name, a helper of its
  own, has no string on that line, so every line of it is taken as running
  one.

* The native functions it calls: a line with an `ffi` on it stands on the
  function it names, `lib/crypto/lisp.vp#aes_ctr_xor`, the block of that
  `def-func` and the head of its file, its includes and what is set up before
  the first function. Not the rest of the file: a change to AES is not a
  change to SHA-256.

* And under every module, the core's native code by its source, the `.vp`
  of `sys/`, `class/`, `gui/` and `service/` and all they include, and what
  builds it, `lib/asm` and `lib/trans`; the host programs; the
  Lisp every task starts with, `class/lisp/root.inc`; and the suite itself,
  `tests/suite.inc` and `cmd/tests.lisp`, with all they import.

The way down stops at a file another module assures: not that file, nor what
is under it by way of it. What is under it and not covered, a native it alone
calls, is stood on by the module that assures it.

It is the source that is hashed, not the boot image, so a change that is
not yet built is tested on the native code that is: build first, as
`rack -b` does. And the rules of what a file names have a version in
the cache, `+test_scan_version`: when the rules change, what a file was
said to name before is read again.

What a file names is found by reading it, not by running it, and it can name
too much, a word in a string that happens to be a path. That costs a run
that was not needed, which is the safe way to be wrong. A module that
stands on a thing in a way that can not be seen in its text, a path put
together as it runs, has to name it in a comment, a line with a string on
it.

## The Cache

`obj/<cpu>/<abi>/tests/cache`, with the objects of the CPU and ABI that is
running. So each machine has its own, and so has the VP64 emulator. It is
not in git.

Each run has a number, one more than the last. A line for each file that was
looked at has its time, a hash of it, SHA-256, the run its content was last
seen to change in, and what it names. A file is read again only when its time
is not what it was. And a line for each module has the run it last passed in,
its counts and how long it took.

A module is run if it has no line, or a file it stands on has changed in a
later run than the one it passed in, and the reason given is which file. A
module that fails has -1 for its run, so it is run every time till it passes.
The counts of a module that is not run are added to the summary as they were.

So a module that is added, or a file that gets its first, makes no other run:
the others stand on less than they did, and none of it has changed.

`system/clean`, that `check` finds nothing wrong in any file, does the
same a file at a time: it keeps which files it has proved, `(test-unproven)`
and `(test-proven)`, and looks only at those that have changed since, or at
all of them if `check` has. A proof is the hash of the file and of
`cmd/check.lisp`, not their times, so it holds on any machine: the file of
them, `tests_system_clean.lisp.proofs` beside the cache, can be given to another
machine, and what is the same there is not looked at again. `tests -a`
deletes it first, and proves the lot.

It is the content that is hashed, not the time, but for a file of more
than 16 MB, a film or a store, which is taken as its time and its length,
`+test_file_most`. A boot image built again
from the same source is the same boot image, and a file changed and changed
back, with no run of the tests between, is as it was. If the tests were run
on the change, they are run again on the change back.

## The Options

* `tests`, what has to be run, of all the modules.

* `tests -m gpu`, the same, of the modules with `gpu` in their path.

* `tests -s`, list what would be run, and why, and run none.

* `tests -u`, list the files with no coverage, how long a change to each
  takes to test and how many modules that is, the longest first: which file
  to give a module next.

* `tests -a`, run every module whatever the cache has.

**A release is tested with `tests -a`**, on every machine, with the install
and the emulated platforms, whatever the cache has. The cache is for the
work between releases.

## What A Release Is Tested With

All of this, from cold, on each machine there is, each CPU and each OS.

* `make install`, from `snapshot.zip`, as a new user has it. If it fails,
  the snapshot is too old for the tree and a new one is wanted.

* `tests -a`, every module.

* `make it`, the boot images of all six CPUs, and the docs.

* `tests -a` on the VP64 emulator, the launch scripts take `-e`. On a
  machine of four cores or fewer, `tests -a -j 500`, a module at a time.
  With them all at once a Raspberry Pi 4 is overrun, and a different test
  with a wait in it fails each time. A module at a time they all pass, in
  six and a half minutes.

* `lint`, which must say `lint: clean`. It is `make`, `make apps`,
  `files obj/vp/ | trace -i -l`, `make trace validate`,
  `files obj/vp_validate/ | trace -i -l` and `relies -q`, all in the one
  session.

* RISC-V and LoongArch under QEMU. The host program is built there first,
  from the source as it is, one left from an older tree has a shorter table
  of calls than the boot image expects and the node dies of it. Then, from
  the cross built boot images, a self hosted `make all boot` must give the
  same image to the byte, and `tests -a` must pass.

A test waits for the event it tests, never on a time. Where it must have a
patience, a reply that may never come, it is a set time sized for the
slowest machine, the emulator: the same time on every machine, so a slow one
is not given more and does not hide a wait that is too short. A farm's
patience slides, `lib/task/jobs.inc`: a child started again for its time
being up makes the next wait twice as long.

## Three Machines

A change to Lisp is the one result on every machine. A change to VP or to a
host program is a result for each CPU. Each machine has its own cache and
works out for itself what to run, so the tests can be asked for on all of
them at once and each does only what it must. What `check` finds in a source
file is the same on every machine, so the one that ran first can give the
others its proofs.

## The Code

`tests/suite.inc`. `(test-file-scan file text)` is what a file names,
`(test-file-info file)` what is known of a file, `(test-stands-on files)`
all that files stand on, `(test-cover-of module)` what a module assures,
`(test-base)` what is under every module, `(test-latest files)` the last run
any of them changed in, and `(run-suite)` does the
rest. `tests/system/suite_cache.lisp` tests them.

## The Lint

```code
lint
lint: clean, 834ms
```

The trace lint works out what each VP function really trashes, and says
where that is not what its header has written down. A build keeps the VP
of each mode it makes, `obj/vp/` and `obj/vp_validate/`. `lint` makes
what has changed, runs the trace lint over every listing under
`obj/vp/`, makes the validating build and runs it over `obj/vp_validate/`,
then `relies -q` on the same build, and prints what any of
it had to say, which is nothing when all is well. `-v` says what each step
took. `cmd/lint.lisp`.

It is run after any change to VP. It is under a second of work on an Apple
M4 Max, and 1.4 seconds from a shell with the session to start and stop. It
was 14 seconds as five commands, each a session of its own, and each of
those waited 2 seconds for nothing.
