# Rack

One command, on every machine there is. `rack "tests -a"` makes every other
machine's tree the same as this one's and has each of them, and this one,
run every test, each on itself, and say how it went. It is how a change is
tested on a Mac, another Mac and a Raspberry Pi at once, in a second when
there is nothing to send, and it was how this system was built from the day
it worked.

There is nothing new in it. The machines find each other and link, the
mesh. A tree is made the same as another, `sync`. A node starts a node, the
host call the launch scripts use. A task is sent to a node of another
machine. `rack` is those four, in a row.

```image
docs/diagrams/rack_run.cwb
```

## A member

A machine is in the mesh while it has a node that is. `./rack.sh up` starts
one that stays, a member, a single node with no terminal, running
`lib/task/rack_member.lisp`. It starts the Net service, listens for and looks
for the other machines, `link -l 3333 -a` and `link -a`, and takes a sync,
`sync -a`. Then it waits.

```code
./rack.sh up        start this machine's member
./rack.sh up -f     start it to follow the tree's git branch
./rack.sh status    is it up, or updating
./rack.sh down      stop it, and only it
./rack.sh run 'rack "tests -a"'
```

```image
docs/diagrams/rack_watch.cwb
```

`rack -v` gives what each session says as it says it, so a run that hangs
shows where. A session's asker, the node that waits for it, writes the time
each second, and if that stops, the asker stopped by hand or gone, the
session stops itself, `lib/task/rack_watch.lisp`: its nodes, a hidden desktop
too, and its files.

`run` is the way in from a shell. The command line is left in a file, the
member runs it as a terminal would, and what it said comes back. Any
command, `./rack.sh run sync` lists who takes a sync.

`./stop.sh` stops every node of a machine, its member too. `./rack.sh down`
stops the member and nothing else. It asks first, by leaving the file
`/tmp/chrysalisp_rack_stop`: the member closes each store kept on its node,
`(storage-stop-here)`, so no volume is left part written, and ends. One
that has not ended in `CHRYSALISP_STOP_WAIT` seconds, 60, busy with a job
or hung, is killed; its volume may then want `storage -C -v`. A member
that ends to be updated, and one stopped to follow a commit, close their
stores the same way.

A member builds nothing and tests nothing. It runs the boot image and the
Lisp it was started on, and goes on doing so while the tree changes under
it. After a change to the Net service, the mesh, sync or `lib/task/rack.inc` itself,
stop it and start it.

But not when the herd has changed it. `rack.sh up` keeps the member in a
loop, started by `nohup` as `rack.sh loop`. A member on a tree with no
`.git`, that the herd has taken to a newer waypoint, leaves the file
`/tmp/chrysalisp_rack_update` and ends. The loop stops the nodes that
member started, and no others, a desktop of someone's is left as it is;
does `make install`; and starts the member again on what was built. If the
install fails, the host programs and boot image that were there are put
back first, so the machine stays in the mesh. A member that ends with no
such file, `down` or a fault, is not started again. What it did is in
`/tmp/chrysalisp_rack.log`. A tree with a `.git` is someone's own, kept by
git, and its member never does this, unless it is followed.

## Followed

```image
docs/diagrams/rack_update.cwb
```

`./rack.sh up -f` is for a machine left to keep itself up to date, a
server, a store of the team's: a git clone kept for it and nothing done in
it by hand. The loop fetches the clone's branch a minute after it starts and
then each 10 minutes. If the branch has moved on, the tree is clean, `git
status` has nothing to say, and the new commit follows from the one it is
at, the member is stopped, the tree fast forwarded to it, and `make install`
done, as for the herd. The member starts again and notes the waypoint, so
the herd takes it on to the machines with no `.git`; and as the machine's
member it starts its store, if it was made a member of one, `storage -j`.

An install that fails says so: `make` fails, or `apps/tui/install.lisp`
leaves `obj/install_failed`, a build that said an error or wrote no native
boot image of the source, as the host program's exit can not. If the
install fails the tree is put back to the commit it was at and built
again, and the commit that failed is not tried again; a newer one is. A tree
with a change of its own is not taken on, the log says so each time it
looks. Each machine followed updates from git itself, not by the mesh, so a
change to what goes between machines, that old and new can not link over,
reaches them all.

`status` says the branch followed and the commit. `down` ends following,
and `up` with no `-f` starts a member that does not follow.

## On Windows

Windows builds no host programs, they come in `snapshot.zip`, so a change to
`src/host` goes with a new snapshot: `make -f Makefile.mingw windows_all` and
`make snapshot`, which writes `snapshot_host`, the hash of the host source
the snapshot was made from. `tests/system/snapshot.lisp` fails while
`src/host` is other than that.

See that the Windows host was made before the snapshot is, by the time of
`obj/x86_64/WIN64/Windows/chrysalisp.exe`: `make snapshot` takes the one that is
there, and the test looks at the source's hash and not at the program. A
`No rule to make target ... SDL.h` is a dependency file of a build from another
place: delete `src/obj/x86_64/WIN64` and make it again.

`rack.bat` is the member and its loop as `rack.sh` has them, in batch,
`up`, `up -f`, `down`, `status` and `run`. The loop is the same file again
in a window of its own, minimised, so it outlives the shell it was asked
from; it runs as a copy in `\tmp`, as a batch file is read while it runs
and git may change it. It says what it is at in `\tmp\chrysalisp_rack_loop`,
and `down` asks it to end by `\tmp\chrysalisp_rack_down`. The nodes the
member started are found by the notes they leave, `launch.bat`. Followed, an update is the commit
from git, its `snapshot.zip` unpacked and the system built by the emulator,
as `install.bat` does, with the same putting back of a commit that fails.
Windows will not let a host program that is running be written, so while a
desktop or other nodes are up the update waits, and the log says so. The
member's files are in `\tmp` of the tree's drive. There is no herd on
Windows, a Windows tree can not say it is at a waypoint, so it updates by
following or by hand.

As it starts, a member does the same for a boot image that is not of the
tree it is on: the tree exactly at its waypoint, its image made from other
source, by hand or by an install that did not finish. The build writes the
files an image is made from beside its id, `boot_files`, and
`(boot-id-tree)`, `lib/asm/boot_id.inc`, works out the id they give now. It
asks once for a tree, so one that `make install` does not mend is said, in
the log, and not built for ever. The id is of the VP source and of the
Lisp the build itself runs, `lib/asm/` and the like.

## What it lets in

A member takes a sync, from its own machine, from the machines named in its
`sync_from`, and by the herd at waypoints, [`docs/ai_digest/sync.md`](sync.md), "And from
whom": a test rig names the machine the work is on. Not outside its tree, a
sync is fenced to the tree.
Only a machine with the same `mesh_key` file can link at all,
[`docs/intro/intro.md`](../intro/intro.md), "A Key". The machine's member of the mesh is the
first of its sessions to start, so start this before a desktop if it is
to be the one. It is not
started unless asked for, and nothing starts it at boot unless you have it
do so.

## The command

```code
rack [-b] [-o ids] [-x machines] [-l machines] [-d paths] "command line"
```

With a machine in the mesh that is not yours, name your rig with `-o`, the
start of the system id of each, `rack -o C96A1B10,D649CA0E "tests"`: every
other machine is left alone, not made the same and not run on, and says
`SKIP`. `-x` leaves out machines by platform the same way. A machine that
will not take this one's sync says `refused`, and is not run on.

1. Each other machine that takes a sync is made the same as this one, what
   differs is sent. Files are not removed there, but those named by `-d`,
   with a `:` between.

2. Each machine that came level, and this one, is sent a task. The task
   starts a session, `lib/task/rack_session.lisp`: a new node, started by the
   host, so on the boot image as it is on disk now. It sizes itself to its
   machine, runs the command line, leaves what it said, stops the nodes it
   started and goes.

3. With `-b` a session before that one runs `make`, `make all boot` and
   `make apps`, so the one that follows is on the new boot image. For a
   change to VP code.

4. A line for each machine comes back.

```code
SYNC arm64/Linux 3 sent 4182 bytes 0 failed 244ms
SYNC x86_64/Darwin 3 sent 4182 bytes 0 failed 136ms
RAN arm64/Darwin Modules: 98, 2 run, 96 as they were Passed: 4644 Failed: 0 RESULT: SUCCESS [1s]
RAN x86_64/Darwin Modules: 98, 2 run, 96 as they were Passed: 4644 Failed: 0 RESULT: SUCCESS [1s]
RAN arm64/Linux Modules: 98, 2 run, 96 as they were Passed: 4644 Failed: 0 RESULT: SUCCESS [3s]
DONE 3711ms
```

`-u name` makes the sessions that user's, a folder of `usr/`, and not
whoever last signed on to each machine, so what a run writes of its own,
an app's settings say, goes to that user's folder.

`-l` names machines to bring level and not run on, as `sync` lists them,
`arm64/Linux`, with a `,` between. For a machine someone is sat at.

`-g` makes each session a desktop, on the machine's own screen: the session
is a desktop, its GUI is up before the command is run, and the
user's apps of `(get :launcher_auto_apps *env*)` open as at a log in. Command lines
with a `;` between are run one after another in the one session, and `-v`
brings back every line they said, not only those of how tests went. So a
look at an app, from inside the system and with no shell on the machine:

```code
rack -g -v -u Test -l arm64/Darwin,x86_64/Darwin \
	"launch desktop/calculator ; widgets -w 10 -t Calculator -d 3 -k text"
```

`launch` opens an app on the node of the GUI, `widgets` gives the tree of
its window a view a line, `input` clicks, turns the wheel and types into
it as a user would, and `grab` its pixels to a file, each waiting with
`-w` for a window just opened. A tree is a few lines, a picture is a lot to
look at: drive with `input`, look with `widgets`, and `grab` only when how
it looks is the question.

```code
rack -g -v -u Test -l arm64/Linux,x86_64/Darwin \
	"launch desktop/docs ; input -w 10 -t Docs -f type=Scroll move wheel up 100 ;
	input -t Docs -f text=crypto.md click ; widgets -t Docs -f type=Md -d 2 -k text"
```

The sessions are apart from the member and from each other's machines. Each
machine builds and tests in its own tree, on its own file system, nothing
is run across machines but the task that starts the session. The fence
round a `run` task stands.

## The parts

* `lib/task/rack.inc`: `(rack-run cmdline [make_first leave_out gone user
  tree gui all skip only said emu node_count]) -> (line ...)`, and
  `(rack-fresh phases [user gui asker emu node_count]) -> str`, the
  sessions of one machine. Each session has a pair of files of its own in
  `/tmp`, so a rack run can be going inside a session of another, which is
  how `tests/solo/rack.lisp` tests it: a node with a system id of
  its own is the other machine, and a small tree is what is sent.

* `lib/task/rack_session.lisp`, a session. `lib/task/rack_member.lisp`, a member.

* `cmd/rack.lisp`, the command. `rack.sh`, the member from a shell.

## Not here yet

* Windows. `rack.sh` is a shell script, and the files a session and a
  member are given their work in are under `/tmp`.

* One rack run on a machine at a time, a session's files are the machine's.

* A machine that does not come level is not run on, and says so. One that
  does not answer in about 30 minutes (1770 s) is `no reply`.

* A test of it. It needs more than one machine.
