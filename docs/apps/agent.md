# Agent

Agent is a helper that is a language model: it answers questions, of the system
or of anything else, looks at the files of the system to find out, and changes them if
you say yes to what it shows you. The Terminal has it too, as the command `ask`.

It needs a model. Either a server of one, that answers the chat completions of the
web: it looks for one on this machine, at `http://127.0.0.1:8000/v1`, till it is told
of another. Or a folder with one in it, that this machine runs itself on its GPU, with
no server at all. Settings below has both. There is none in the tree.

## The Window

* Down the left are the sessions, the last spoken in first. A click shows one,
  and what is typed next carries it on.

* On the right is what was said: your words, its answer, and each command it
  ran with the first of what that printed. Code is coloured, and lines that are
  too long are folded at the words.

* The line at the bottom is typed in wherever the mouse is in the window. Enter
  asks. One question at a time in a session, but another session may be asked
  something meanwhile. Up and down go through what you have asked before, kept from
  one run to the next, and page up, page down and the wheel move the page.

* The line under that says what it is at and for how long, and, of a server that
  tells, if the model is in memory: `model unloaded`, which is loaded again by the
  next question, `model loading 42%`, or `model loaded`. A model of this machine's
  own has to hear all of a talk again if it was let go of since, a minute for a long
  one, and says `model reading the talk 42%`. A new session has none of that to hear.

* Any of what was said can be selected, by a drag, a double click for a word, three
  for a line and four for a paragraph, and Ctrl C copies it. Lines that were folded
  to fit come out whole. With none selected it copies the last answer. Ctrl V, or
  the paste button, puts what was copied in the line you type in, wherever the mouse
  is, its lines joined into one.

* Ask to see a picture or a diagram and it is put in the talk, as Docs has one on a
  page, one wider than the page in a scroll of its own. It is a `.cwb`, `.svg`, `.png`,
  `.jpg`, `.cpm` or `.tga` of this system. The Terminal has no place for one, so `ask`
  says where it is.

* Ask to see some code, or a part of a document, and it is put there the same way, in
  colour and as it is in the file, a function or as much as you say. The model does not
  type it out, so it is quick and there is no slip in it.

* Tab finishes the word or the path before the cursor, as far as there is only one
  way for it to go on. Where there are more the line of status has them, words
  the commonest first, and each Tab after that puts the next one in. A word that is
  misspelt becomes the nearest to it, by its letters and by its sound, and Tab again
  tries the next.

* It opens as it was left: where it was and how big, the session, what you have
  asked and a line half typed, kept in `agent.tre` of your home as it goes, not
  only as it is closed.

* The buttons are a new session, copy, paste, delete, which is
  pressed twice, and stop, which is Esc too. The tick and the cross are for a
  change to files, below.

## Settings

The last button opens a small window of its own, as the file picker is.

* **server** is the address of any server that has the chat completions of the web,
  on this machine to begin with. An address with no `http://` is taken to be
  `https://`, unless it is this machine.

* A **folder** there, `/a/folder/with/the/model`, is a model that the system runs itself,
  `docs/ai_digest/language_model.md`: as it was given out, its `config.json`,
  `vocab.json`, `tokenizer.json` and `.safetensors` files. Only one make of them can be
  run so yet, and it wants a machine with 64 GB of memory. It is put in memory by the first
  question, some 9 seconds, and let go of when nothing has been asked for ten minutes. There is
  not room for it beside a server that has a model in memory, and it says so.

* **model** is which of its models, the first it has if it is left empty. The glass
  asks the server what it has, and a click on one picks it.

* **folder of a small model that guesses for it** is for a model that the system runs
  itself: some are given out with one, and it says code and the like half as quickly again
  with it. Left empty, it is looked for in `draft/` in the model's folder or beside it.

* **key** is for a server that asks for one. It is kept in `agent_server.tre` of your folder,
  that only you may read and that git and the sync leave out. It is sent to this
  machine or over `https://`, never where it could be read on its way.

* The laptop puts it all back to this machine. The tick keeps what is there, the
  cross and Esc leave it as it was.

It says under those where what you ask goes. With a server that is not on this
machine your questions go to it, and so does what is in the files the helper reads
for you: the line of status says so for as long as it is set. No model is shown a
key, of a server or of the mesh: it may not read those files, and one that turns up
in anything it does read is taken out.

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
read: `files`, `grep`, `cat`, `head`, `tail`, `wc`, `stat`, `diff`, `sort`, `unique`,
`slice`, `sed`, `hash`, `dump`, `check`, `brackets`, `forward` and `tca`. Each
command of a pipe is looked at before any is run, `(agent-refuses)` of
`lib/agent/agent.inc`, and one that is not of these is not run. What it is told
of the system at the start is `lib/agent/briefing.md`.

## Changing Files

It can change files too, as many as it is asked to, but only if you say so. It
does it with `edit`, and no other way, `docs/ai_digest/edit_command.md`.

* The edit is done to copies, under `cache/agent/`, and what it would change is
  shown as `diff` has it: what comes in is green, what goes out is red. Enter or
  the tick makes it, Esc or the cross leaves it. In the Terminal `ask` waits for
  a `y`.

* One yes is for all of that edit, a file or a thousand. What you were shown is
  what is written. If one of the files has been changed meanwhile none of them is.

* An edit that would leave the brackets of a source file not matching is not
  shown to you, it goes back to be done again.

* A script of `edit` is Lisp, so it is read before it is run: only the `edit-`
  commands, and Lisp of numbers, strings and lists. There is no `while` and no
  `until`, as one that never ends could not be stopped.

* Nothing under `obj/`, `cache/`, `keys/` or `.git`, and nothing outside the
  system, can be changed. It deletes no file.

There is no undo but the one `git` gives you, so commit before a big one.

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

* `service/talker/` is the service `@Talker`, which has the model of a folder on the
  GPU, `lib/language/`. `(chat-ask)` of `lib/agent/chat.inc` asks it in place of a
  server, and is told the same events.

* `service/model/app.inc` is for any app: `(model-turn request told)` is one
  question and its answer, told as it comes, `(model-sessions)`, `(model-talk id)`
  and `(model-drop id)`.

* `lib/agent/agent.inc` is the helper, `(Agent url model told [session
  key])` and its `(:say words)`, which asks, runs what is called, and goes on till it is done.
  `lib/agent/change.inc` is the edit made to copies, `(change-make)`, and then to
  the files, `(change-do)`, and `lib/agent/run.inc` a command line run while it may
  be told to stop.

* `apps/desktop/agent/` is the window. It never waits for an answer: a task of
  its own, `child.lisp`, has the agent and mails what it says.
