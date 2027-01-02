# Agent

Agent is a helper that is a language model: it answers questions, of the system
or of anything else, and looks at the files of the system to find out. It only
reads. The Terminal has it too, as the command `ask`.

It needs a server of a model on this machine, one that answers the chat
completions of the web, at `http://127.0.0.1:8000/v1`. There is none in the tree.

## The Window

* Down the left are the sessions, the last spoken in first. A click shows one,
  and what is typed next carries it on.

* On the right is what was said: your words, its answer, and each command it
  ran with the first of what that printed. Code is coloured, and lines that are
  too long are folded at the words.

* The line at the bottom is typed in wherever the mouse is in the window. Enter
  asks. One question at a time in a session, but another session may be asked
  something meanwhile.

* The buttons are a new session, a copy of its last answer, delete, which is
  pressed twice, and stop, which is Esc too.

## The Command

```code
ask how do I make a button light up
ask -c and how is it put out again
ask -l
```

`-c` carries on with the last session there was, `-l` lists them, and `-v` shows
what it thinks and what its commands print as well.

## What It May Do

It has one tool, a command line of ChrysaLisp, and of the commands those that
read: `files`, `grep`, `cat`, `head`, `tail`, `wc`, `diff`, `sort`, `unique`,
`slice`, `sed`, `hash`, `dump`, `check`, `brackets`, `forward` and `tca`. Each
command of a pipe is looked at before any is run, `(agent-refuses)` of
`lib/agent/agent.inc`, and one that is not of these is not run. What it is told
of the system at the start is `lib/agent/briefing.md`.

It can be wrong, and says what is wrong as surely as what is right. Look at the
file and the line it gives.

## Sessions

A session is a file of your home, `talk_<id>.tre`, all that was said in it. Git
and the sync between machines leave those out. What commands printed is let go
of from the older part of a talk that has grown long, never your words nor its
answers.

## How It Is Made

* `service/model/` is the service `@Model`, one for the machine, started by the
  first that asks. It keeps the sessions and asks the server, by a task of its
  own for each question, `child.lisp`, where all that is known of the server is.
  It runs no command: what the model calls goes back to who asked. It goes when
  nothing has been asked for ten minutes.

* `service/model/app.inc` is for any app: `(model-turn request told)` is one
  question and its answer, told as it comes, `(model-sessions)`, `(model-talk id)`
  and `(model-drop id)`.

* `lib/agent/agent.inc` is the helper, `(Agent url model told [session])` and its
  `(:say words)`, which asks, runs what is called, and goes on till it is done.

* `apps/desktop/agent/` is the window. It never waits for an answer: a task of
  its own, `child.lisp`, has the agent and mails what it says.
