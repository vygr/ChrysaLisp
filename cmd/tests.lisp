(import "lib/options/options.inc")
(import "tests/suite.inc")

(defq usage `(
(("-h" "--help")
"Usage: tests [options] [path] ...

    options:
        -h --help: this help info.
        -m --match str: only the modules with str in their path.
        -n --no-demos: not those of the 3D demos and games,
            tests/apps/demos/, for a small machine, as a Raspberry
            Pi 4 is, which they are not for. On an emulated CPU
            they are left out without it. One is run by its name,
            or -m, on any.
        -l --list: list the modules, do not run them.
        -v --verbose: show every test, not just the failures.
        -f --frames: record stack frames, so an error says what
            was running. Slower.
        -j --jobs num: max modules per batch, default 0, as
            suits: 1, no two take as long.
        -c --counts: end with a line of counts, not the summary.
            The task of a batch is run with this.
        -a --all: run every module, whatever the cache has. For
            when the cache itself is in doubt, and for those in
            tests/release/: a tree new to a machine has no cache,
            and runs every other one without it.
        -s --stale: list the modules that would be run, and why,
            run none.
        -u --uncovered: list the files no module assures, with how
            long, s, and how many modules, a change to each runs, the
            longest first. Run none.
        -w --watch: run each module alone, one after another, and
            say at the end how long each kept the other tasks of
            its node from running, the longest first, and the
            check it was on its way to. To profile by, on one
            node and a quiet machine: what is slow, and what is
            to give way.
        -r --report hex: mail each check, as it is made, to this
            mailbox. A farmed batch is given it, its farm says
            where each module is, and a late one's last check.
        -e --leaks: run each module alone, one after another, in
            a task of its own on this node, twice, and fail one that
            leaves the node holding more after its second run than
            before it, once what a task's end lets go of is let go
            of, (kernel-stats :t): what grows each time is a leak,
            what is made once and kept is not. Slower.

    Run the unit tests, tests/lib/math/bsp.lisp is that of
    lib/math/bsp, or just the module paths given.

    A run says how it goes as it goes, always, a line each that
    starts =p=, so it can be watched: plan, then cached or dirty
    for each module and why, start and done as each one runs,
    start with how long it took the last time it ran, ms, fail
    with what a module failed, as soon as it is done, at
    with a module's last check, once a second as it moves, lost
    for one whose batch had no result, and end.

    The modules run in parallel, a batch to a task, over the
    nodes. If they all fit in one batch they run in this task,
    one after another, so a large -j is a serial run.

    A module in tests/solo/ changes the network, so those are
    run one at a time, after all the others. One in tests/release/
    is run only with -a, for a release, after those.

    A module assures the source file it has the name of, or the
    files of the folder, and what a line of it that starts ;assures
    names besides, and those are covered. When a file changes, the modules
    that assure it are run, and no other that stands on it. Only
    for a file that no module assures is all that stands on it run,
    what imports it or names it. A module is run too when it has
    changed itself, or failed the last time. If not, its counts are
    as they were. A run that is stopped has kept what it found: stop it
    at a bad failure, mend that, and run it again, and it goes on with
    what had not run, what failed and what the change is assured by.

    Prints the failures and a summary.")
(("-m" "--match") ,(opt-str 'opt_m))
(("-n" "--no-demos") ,(opt-flag 'opt_n))
(("-l" "--list") ,(opt-flag 'opt_l))
(("-v" "--verbose") ,(opt-flag 'opt_v))
(("-f" "--frames") ,(opt-flag 'opt_f))
(("-j" "--jobs") ,(opt-num 'opt_j))
(("-c" "--counts") ,(opt-flag 'opt_c))
(("-a" "--all") ,(opt-flag 'opt_a))
(("-s" "--stale") ,(opt-flag 'opt_s))
(("-u" "--uncovered") ,(opt-flag 'opt_u))
(("-w" "--watch") ,(opt-flag 'opt_w))
(("-e" "--leaks") ,(opt-flag 'opt_e))
(("-r" "--report") ,(opt-str 'opt_r))
))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_m :nil opt_n :nil opt_l :nil opt_v :nil opt_f :nil opt_j 0 opt_c :nil opt_a :nil opt_s :nil opt_u :nil opt_w :nil opt_e :nil opt_r :nil
				args (options stdio usage)))
		(defq modules (cond
				((nempty? (rest args)) (rest args))
				(opt_m (test-modules opt_m))
				((test-modules-here opt_n))))
		(cond
			(opt_l (each (const print) modules))
			((catch
					(run-suite modules opt_v opt_f (max opt_j 1) opt_c opt_a opt_s opt_w opt_e :t opt_r opt_u)
					(progn
						(print "CRITICAL ERROR: Test suite crashed or threw exception.")
						(print "Error object: " %0)
						:t))))))
