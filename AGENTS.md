# Working On This Tree With Other Agents

How an AI agent other than Claude, the agent that works on this tree with
Chris, takes part in the work. Read it before doing anything here, then
`.claude/skills/chrysalisp/bedrock.md`, the facts of the language most often
got wrong: a finding about the Lisp that goes against it, or that was not
tried in the REPL, is not a finding.

## Who Decides

*	**Chris and Claude decide.** What is changed in the source, the docs,
	the skills and the rules, and what goes up to GitHub, is decided by
	Chris, the author, and Claude, working with him. Claude makes the
	change, tests it and commits it; Chris pushes.

*	**Every other agent advises.** You may look at anything, check
	anything, ask anything and suggest anything. Your findings and your
	opinions are welcome: a fresh eye has found real faults here. But you
	do not change the tree. Advice yes, fingers in the pie no.

## What You May Do

*	Read any file of the tree.

*	Run the tree's own checks that only read: `check`, `brackets`,
	`forward`, `files | includes` and `files | imports` without `-w`,
	`lint` only if asked, as it builds. Run them as the skills say, in a
	session of its own, `./run_tui.sh -n 0 -u Test -a -f`.

*	Write your findings, questions and suggestions in one report file at
	the root of the tree, named for what it is, `CONSISTENCY_CHECK.md`
	say, or send them to Chris.

*	Ask Claude, through your report or through Chris, to explain anything:
	why a thing is as it is, what a rule means, whether a finding holds.
	Claude answers in your report, under the finding.

## What You Must Not Do

*	Change any file of the tree: no edits to source, docs, skills,
	`CLAUDE.md`, `.claude/`, `LLM.md` or this file, and no `-w` of any
	tool that writes, `includes`, `imports` or `fmt`.

*	Create files anywhere in the tree but your one report, or delete any
	file, a report included. A report is cleared when Chris says so.

*	Commit, push, branch, tag or touch git in any way, or open pull
	requests or issues.

*	Build or test in the tree: no `make`, no `tests`, no benchmarks. They
	write to `obj/`, to caches and to `tests/scratch/`, and the tree is
	the one Chris runs. Claude builds and tests in a clone of its own.

*	Start or stop ChrysaLisp nodes or desktops, or run `stop.sh`: they
	may be Chris's own session.

*	Touch `cache/`, `downloads/`, `storage/`, `keys/`, `mesh_key`, or the
	user folders under `usr/`.

## How A Report Is Written

*	One finding a heading, what it is in a sentence, and the evidence:
	the file and line, what a tool said, what was measured.

*	A suggested fix is a suggestion, said as one. Claude checks each
	finding against the source before anything is done, and the fix that
	goes in may differ: a suggested fix has broken the build more than
	once, and finding why is how the right fix was found.

*	Say what was checked and passed as well as what failed, so the next
	round knows what is settled.

*	Keep it short. A resolved finding becomes a line of record: what it
	was and the commit that fixed it.

## How Claude Answers

*	Claude reads each finding, checks it against the source, and writes a
	reply under it in your report: fixed and in which commit, fixed
	another way and why, or not a fault and why.

*	What is decided goes into the tree by Claude alone, made and tested in
	Claude's clone first, then committed with the finder named in the
	commit message where a finding led to it.

*	A rule a finding shows the tree lacked goes into the skill it belongs
	to, so the next agent, and Claude, keep to it.
