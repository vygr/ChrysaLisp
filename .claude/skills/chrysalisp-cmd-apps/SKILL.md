---
name: chrysalisp-cmd-apps
display-name: ChrysaLisp CMD Apps
description: Use when writing or modifying ChrysaLisp command-line apps (cmd/*.lisp) — options, stdin/stdout, pipes, and pipe-farm parallelism.
---

# ChrysaLisp CMD App Skill

A ChrysaLisp command app is a short-lived task in `cmd/` named
`<name>.lisp`. It takes options and paths, does work on them, and writes
results to stdout. The general ChrysaLisp disciplines (see the
`chrysalisp` skill, `LLM.md`, and `docs/ai_digest/`) apply on top of these
app-specific patterns.

## Contents

Find the task below and read that section in full before acting.

*	**[How CMD Apps Run](#how-cmd-apps-run)**
	How the TUI launches a command, and what stdin, stdout and pipes are.

*	**[Canonical Structure](#canonical-structure)**
	The skeleton every command follows, starting from `cmd/template.lisp`.

*	**[Key Patterns](#key-patterns)**
	Options, reading stdin or file arguments, and `pipe-farm` parallelism.

*	**[Stdin and the Task Mailbox](#stdin-and-the-task-mailbox)**
	Stdin has its own mailbox, so the task mailbox is free for the app.

*	**[Trying Code from the Command Line](#trying-code-from-the-command-line)**
	`lisp -r` snippets from the host shell.

*	**[Examples](#examples)**
	Existing commands to copy from, by what each demonstrates.

## How CMD Apps Run

CMD apps run inside the TUI or Terminal app (`apps/tui/`), which uses
the `Pipe` class from `lib/task/pipe.inc`:

*	You type bare command names — no `cmd/` prefix, no `.lisp`
	extension. Each element of the command line resolves to
	`cmd/<name>.lisp` automatically, with its remaining words passed as
	arguments.

*	The kernel launches each task and runs its `main` function (via
	`class/lisp/run.vp`), so the app's entry point is `(defun main ())`.

*	Elements are chained into a pipeline; each element's stdout feeds
	the next element's stdin, all via message-passing streams.

*	**Task distribution binders** control where each stage is placed in
	the cluster (see `LLM.md` and `docs/ai_digest/task_pipelines.md`):

	*	`|` (distribution): launches the next task with
		`+kn_call_run`, triggering emergent load balancing. The search
		starts at the previous task's node, so stages land near their
		data source.

	*	`!` (pinning): launches the next task with `+kn_call_pin`,
		pinned to the exact same node as the previous task. Use it for
		communication-intensive stages that should share local memory.

*	Example:

	files obj/vp/ | grep class/ | trace -l

## Canonical Structure

Copy `cmd/template.lisp` as the starting point:

	(import "lib/task/options.inc")
	(import "lib/task/cmd.inc")

	(defq usage `(
	(("-h" "--help")
	"Usage: template [options] [path] ...

	    options:
	        -h --help: this help info.
	        -j --jobs num: max files per batch, default 0, as suits.

	    If no paths given on command line
	    then will take paths from stdin.")
	(("-j" "--jobs") ,(opt-num 'opt_j))
	))

	;do the work on a file
	(defun work (file)
		(print "Work on file: " file))

	(defun main ()
		;initialize pipe details and command args, abort on error
		(when (and
				(defq stdio (create-stdio))
				(defq opt_j 0 args (options stdio usage)))
			(farm-files (first args) (options-files args) opt_j (# (each (const work) %0)))))

## Key Patterns

*	**Options:** The `usage` form is a quasiquote: the first element
	pairs `("-h" "--help")` with the help text, one string: a double
	quote in it is written `\q`, as a bare `"` ends the string there and
	the help printed and the commands reference are cut short
	(`tests/system/cmd_help.lisp` catches it); each following element
	is `(short long) ,(handler 'var)` where handler is `opt-flag`,
	`opt-num`, or `opt-str`. Initialize every option variable with its
	default before `(options stdio usage)` runs — typically in the same
	`defq` — because options only overwrites what was given on the
	command line.

*	**Args and stdin:** `(options stdio usage)` returns the remaining
	args; `args`[0] is the program name. The files to do are
	`(options-files args [exts])`: those named, or a line each of stdin if
	none is, and only those that end in one of `exts` if it is given,
	`+source_exts` for source. A command that reads one stream takes it by
	`(options-input args fn)`. Neither is written out by hand. `lines!`, where
	it is needed, stops at the first line its function gives other than
	`:nil`, as `some!` does, so a function that ends in a `push` ends in
	`:nil`.

*	**The `-j` option, one rule for all:** `-j num` is the most files to
	a batch, exactly that. `-j 0`, the default, lets the command decide.
	A command does not write its own farm: `(farm-files cmd files opt_j
	here [took least patience])` of `lib/task/cmd.inc` has it, where `cmd`
	is `(first args)` and your flags, without the `-j`.

	*	No more files than a batch, and it is `(here files)` in this
		task, at once: no size asked, no node counted. A child is told
		how many it has as its `-j`, so it only gets to work.

	*	More, and the command farms itself. With `-j 0` that is a batch
		for each node of this machine, the files dealt out biggest
		first, each to the batch with the fewest bytes so far, and on one
		node all of them here. Under `least` files is not worth a task.

	*	An app that searches files calls `(files-search pattern whole_words
		regexp ignore_case files)`, a farm of `grep`: the Editor and Docs.

	*	What each batch said goes to `(took said)`, `prin` if not given:
		a merge of partial results, as `docs` and `hbook` have.

	*	A file of a batch that never answered is said on stderr. Of a
		command that is silent when all is well, silence was taken for
		it.

	*	Many files are done by one task: a file that throws is to be
		caught and said, the handler giving `:t`, or the rest of its batch
		is lost with it, and nothing of one file may be left for the next.

	*	Batches come back biggest file first, not in the order given. A
		command whose lines do not name their file, `fmt`, does them here.

	*	One whose time does not go by the size of its files gives its own
		number in place of 0: `tca` 48, in their order, as files near
		each other are assured by the same modules, and `tests` 1.

*	**Quoting:** a batch goes to its child as `(slice (str files) 1 -2)`,
	the paths printed without their list's brackets. Each path stays quoted, so one with a
	space is still one argument to the child. Encode tricky arguments
	(e.g., patterns) with `hex-encode` and decode them on the child
	side (see `cmd/grep.lisp`).

*	**Cooperative scheduling:** Call `(task-slice)` periodically in
	long loops (e.g., per line of a large file) so the scheduler can
	run other tasks.

*	**Output:** Write results to stdout with `print`/`prin`; that is
	all the pipe needs.

## Stdin and the Task Mailbox

A command's stdin stream has its own mailbox. `(task-mbox)` is only used to
receive the stdio init message, read by `(create-stdio)`, and is free for the
app's own use after that.

## Trying Code from the Command Line

*	`lisp -r ...` reads the remainder of the command line into the REPL, so
	a pattern can be tried before it goes into a cmd app:

	`echo "lisp -r (print (* 123 456))" | ./run_tui.sh -n 1 -f`

*	The finished app is run the same way, by piping its command line to the
	TUI: `echo "files cmd/ .lisp | wc -lc" | ./run_tui.sh -n 1 -f`

## Examples

*	`cmd/template.lisp`: minimal starting point.

*	`cmd/wc.lisp`: multiple flags, default-all behavior, single-file
	fast path.

*	`cmd/grep.lisp`: a positional pattern argument, many modes,
	hex-encoded pattern passing, and both file-mode (farmed) and
	stream-mode (stdin) paths.
