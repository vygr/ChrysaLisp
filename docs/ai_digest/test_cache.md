# The Tests Are A Cache Of Results

The unit tests, `tests/<category>/test_<name>.lisp`, are run with the `tests`
command, and their results are kept. A module is run again only when
something it stands on has changed. In Chris's words, "view the tests as a
cache of results, when those results go invalid we rerun that level of the
cache and its effects ripple out".

```code
tests
Modules: 85, 2 run, 83 as they were
Passed: 4112
Failed: 0
```

So the test of a change is as big as the change. An edit to a library runs
the modules that use it. An edit to what is under everything, the boot
image, runs them all. An edit to a doc runs only the modules that read
docs, `test_apps` and those that name it.

```image
docs/diagrams/test_cache.cwb
```

## What A Module Stands On

* The module itself.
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
  builds it, `lib/asm`, `lib/trans` and `lib/boot`; the host programs; the
  Lisp every task starts with, `class/lisp/root.inc` and
  `class/lisp/task.inc`; and the suite itself, `tests/suite.inc` and
  `cmd/tests.lisp`, with all they import.

The native code of a library or an app is in the boot image too, but only
what calls it stands on it. A change to the core's VP is a change to what is
under everything; a change to a library's or an app's is not. A
change to the AES block of `lib/crypto/lisp.vp` runs `test_gcm` and
`test_tls`, `test_suite_cache`, which reads that file, and what else reaches
it, `lib/net/` and the apps, not every module.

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

A line for each file that was looked at, when it was changed, a hash of it,
SHA-256, and what it names. A file is read again only when it has changed.
And a line for each module, a hash of the hashes of all it stands on, and
its counts.

A module is run if it has no line, or the hash it would have now is not the
one on its line. A module that fails keeps its line with `-` for its hash,
so it is run every time till it passes, and the reason given is that it
failed. The counts of a module that is not run are added to
the summary as they were.

It is the content that is hashed, not the time, but for a file of more
than 16 MB, a film or a store, which is taken as its time and its length,
`+test_file_most`. A boot image built again
from the same source is the same boot image, and a file changed and changed
back, with no run of the tests between, is as it was. Only the last result
of a module is kept, so if the tests were run on the change, they are run
again on the change back.

## The Options

* `tests`, what has to be run, of all the modules.
* `tests -m gpu`, the same, of the modules with `gpu` in their path.
* `tests -s`, list what would be run, and run none.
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
them at once and each does only what it must.

## The Code

`tests/suite.inc`. `(test-file-scan file text)` is what a file names,
`(test-file-info file)` what is known of a file, `(test-stands-on files)`
all that files stand on, `(test-base)` what is under every module,
`(test-key module base)` the hash of a module, and `(run-suite)` does the
rest. `tests/system/test_suite_cache.lisp` tests them.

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
