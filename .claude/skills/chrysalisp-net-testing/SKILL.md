---
name: chrysalisp-net-testing
display-name: ChrysaLisp Multi-Instance & Network Link Testing
description: Use when running, debugging, or testing network links, server/client protocols, and multi-instance ChrysaLisp setups, several sessions on one machine, and whenever a machine that is not the user's is in the mesh, a friend's server dialled over the internet with mesh -t, before any sync or rack run.
---

# ChrysaLisp Multi-Instance & Network Link Testing Skill

This skill documents the available ChrysaLisp network tests in `tests/net/`, how they operate, and how to run them across single-machine and multi-machine environments.

---

## Contents

Find the task below and read that section in full before acting.

*	**[1. Network Test Inventory in `tests/net/`](#1-network-test-inventory-in-testsnet)**
	What each network test is, how it runs, and what it covers.

*	**[2. In-Process Unit Tests (`tests/lib/net/url.lisp`, `tests/lib/net/json.lisp`)](#2-in-process-unit-tests-testslibneturllisp-testslibnetjsonlisp)**
	The URL and JSON tests that run inside the normal suite.

*	**[3. Automated Single-Machine Loopback Test (`test_loopback.sh`)](#3-automated-single-machine-loopback-test-test_loopbacksh)**
	Two instances on one machine joined by a TCP link. How it works and how to
	run it.

*	**[4. Multi-Machine Cluster Diagnostic Tool (`tests/net/cluster.lisp`)](#4-multi-machine-cluster-diagnostic-tool-testsnetclusterlisp)**
	Checking a live cluster across machines on the LAN.

*	**[5. Driving Another Machine (`remote_onslaught.lisp`)](#5-driving-another-machine-remote_onslaughtlisp)**
	A worked example: open a game on another machine's GUI, get the mailbox
	id of its service back, and play it from here. How to reach a service
	whose name is not seen across machines.

*	**[6. Several Sessions On One Machine](#6-several-sessions-on-one-machine)**
	Read before launching a second instance by hand: each is a session that
	stops only itself, and how to keep two apart.

*	**[7. Machines Of Others In The Mesh (Mandatory)](#7-machines-of-others-in-the-mesh-mandatory)**
	A friend's server dialled over the internet with the same key: what
	it can do here, what a sync takes, and how to test without touching it.

*	**[8. Rules Of Distributed Code (Mandatory)](#8-rules-of-distributed-code-mandatory)**
	Where a task may run, and how farms, children and links end.

## 1. Network Test Inventory in `tests/net/`

The `tests/net/` directory contains three categories of network tests:

| Category | File(s) | Execution Mode | Scope |
| :--- | :--- | :--- | :--- |
| **Unit Test Suite** | `tests/lib/net/url.lisp`, `tests/lib/net/json.lisp` | Standard test suite (`tests`) | In-process URL & JSON parsing |
| **Loopback Link** | `test_loopback.sh` (`srv_loopback.lisp`, `cli_loopback.lisp`) | `./tests/net/test_loopback.sh` | Single-machine multi-instance TCP link |
| **Cluster Diagnostic** | `tests/net/cluster.lisp` | `./run_tui.sh -f -s tests/net/cluster.lisp` | Physical LAN multi-machine cluster probe |

---

## 2. In-Process Unit Tests (`tests/lib/net/url.lisp`, `tests/lib/net/json.lisp`)

These modules are part of the ChrysaLisp test suite, found automatically as every module is:

*	`tests/lib/net/url.lisp`: Tests URL encoding, decoding, path splitting, hex-escaping, and query parameter extraction.

*	`tests/lib/net/json.lisp`: `json-to-tre` of scalars, escapes, arrays, objects and nested ones; `json-from-tre`; parsing from a stream and the maps and sets of a tree.

### Running via Test Harness

Name the two to run just them, `tests tests/lib/net/url.lisp tests/lib/net/json.lisp`. From the host shell, `-m net` runs every module with `net` in its path, these and seven more:
```bash
echo "tests -m net" | ./run_tui.sh -f
```

Inside an interactive TUI or Terminal session:
```lisp
tests
```

---

## 3. Automated Single-Machine Loopback Test (`test_loopback.sh`)

Validates TCP point-to-point network links (`service/net/link`), inter-node routing, and remote task dispatch (`open-remote`) on a single machine without requiring LAN peers or network access.

### How It Works

*	**Driver**: `tests/net/test_loopback.sh` orchestrates two independent ChrysaLisp VM instances on the local machine:

	1. Launches the server, `tests/net/srv_loopback.lisp`, in the background, a session of its own, `-a -n 10`: ten nodes, alone, so it does not join the machine's mesh. Once its ten are up it listens on `:4567`.

	2. Polls with `lsof` until port 4567 is active.

	3. Launches the client, `tests/net/cli_loopback.lisp`, `-a -n 10` too, so the link it makes is the only way the two meet.

	4. The client connects to `127.0.0.1:4567`, discovers all 10 remote server nodes (20 nodes total), and dispatches `(kernel-stats)` tasks to every remote node via `open-remote`.

	5. Collects all responses within one 10 second timeout and verifies all results originated from remote nodes, then ends, and its session with it.

	6. The server sees the client's nodes go and ends, and its session with it; one no client came to ends after a minute. The driver waits for it. No `stop.sh`, which would stop every node of the machine, a desktop of the user's too.

### How to Run

```bash
./tests/net/test_loopback.sh
```

A successful run terminates with:
```
=== LOOPBACK TEST RESULT: SUCCESS ===
```

---

## 4. Multi-Machine Cluster Diagnostic Tool (`tests/net/cluster.lisp`)

Inspects and verifies a live multi-machine ChrysaLisp cluster across local and remote physical machines over the local network (LAN).

### How It Works

`tests/net/cluster.lisp`:

1. **Starts `@Net` Service**: Checks `(mail-enquire "@Net,")` and automatically launches `(open-child "service/net/app.lisp" +kn_call_run)` if not already active.

2. **Dynamically Stabilizes Local Nodes**: Calls `(net-quiet 500000 6)` to wait until all local CPU node background processes finish booting and settle (no hardcoded node counts).

3. **Starts LAN Auto-Discovery**: Executes `(pipe-run "link -a" prin)` to listen for UDP broadcast beacons from network peers on port 3334.

4. **Waits for Peers & Stabilizes**: Dynamically waits for peer nodes to appear (`(> (length (lisp-nodes)) (length local_nodes))`) and stabilizes cluster topology with `(net-quiet 500000 8)` (4 seconds of network silence).

5. **Probes Entire Cluster**: Dispatches `cluster -v` to launch non-blocking asynchronous probes concurrently via `+kn_call_pin` across all nodes on all machines.

6. **Reports Topology Summary**: Reports CPU/OS/ABI architecture per machine, task counts, memory usage, stack depth, and discovered services (`@Net`, `@Lock`, `Terminal`), validating zero bad task counts.

### How to Run

Test under **both** native host and VP64 emulator modes:

*	**Native Host Execution:**
	```bash
	./run_tui.sh -f -s tests/net/cluster.lisp
	```

*	**VP64 Emulator Mode (`-e`):**
	```bash
	./run_tui.sh -e -f -s tests/net/cluster.lisp
	```

A successful run terminates with:
```
=== CLUSTER QUERY: SUCCESS ===
```

---

## 5. Driving Another Machine (`remote_onslaught.lisp`)

`tests/net/remote_onslaught.lisp` is a worked example of doing real work on
another machine over a link. It finds the other machine with `link -a`,
probes its nodes for the one that can see the `Gui` service, and pins a task
there that opens the Onslaught game and mails back the mailbox id of the
game's service. The bot is then run on this machine, `onslaught -m id -b 60`,
playing the game on the other one over the link, reading its state and
setting its keys 20 times a second. The other machine needs `./run.sh` and
`link -l 3333 -a`. Run it with:

```bash
./run_tui.sh -f -s tests/net/remote_onslaught.lisp
```

The game declares itself as `@Onslaught`, and an `@` name is only seen on its
own machine, so a `(mail-enquire)` from here does not find it. But a mailbox
is good from anywhere, mail is routed by its id. So the way to reach a system
wide or local service on another machine is to have a task over there look
the name up and send the mailbox id back.

The same pattern, a task string given to `(open-task code node +kn_call_pin 0
mbox)` that mails its result to a reply mailbox passed in as hex, runs
anything on a remote node, the unit tests with `(pipe-run "tests" ...)` for
one. It is not a suite module, it is not named `test_`.

---

## 6. Several Sessions On One Machine

Each launch, `run.sh` or `run_tui.sh`, is a session: the nodes it started and
those they start, with link names of their own, so two on one machine do not
meet unless they link. A session stops only itself, `funcs.sh`: a TUI or a
script when its first node exits, a desktop when its last front goes. Nothing
else stops it, a killed launch script neither.

*	**Two apart:** `-a`, alone, keeps a session from joining the machine's
	mesh by itself, so a link between two, `service/net/link`, is the only way
	they meet, as `test_loopback.sh` has it.

*	**Ending:** a script ends its session by ending, `(pii-exit)`; one that
	serves others ends when what it served has gone, or after a patience, as
	`srv_loopback.lisp` does, never by being killed from outside.

*	**Never `stop.sh`** to clear up after a test: it stops every node of the
	machine, whoever started it, a desktop of the user's too. Stop a node of
	your own by its pid. The `-b` base offset is gone with the shared stop it
	kept a second instance from.

---

## 7. Machines Of Others In The Mesh (Mandatory)

A machine joins a mesh by having the same `mesh_key`, on a LAN by itself or
over the internet by dialling one that has TCP port 3333 open,
`./rack.sh run 'mesh -t host.example.com'`. `./rack.sh run mesh` and
`./rack.sh run cluster` then show it, its nodes and its services.

*	**The key trusts everything.** Each end of a link proves it has the key,
	`service/net/door.inc`, and after that the link carries any mail: the
	other machine can use any service here and start a task on any node
	here, and here there. Only give the key to people the user trusts.

*	**A sync is not forced on anyone.** The Sync service takes a push only
	from its own machine, from those named in `sync_from` at the root of the
	tree, and by the herd at waypoints, `lib/files/sync.inc`, "Who takes a
	sync", and the `chrysalisp-dev-cycle` skill, Who Takes A Sync. A guest
	with a `.git`, or with work of its own, takes nothing from here and
	gives nothing here. A guest whose Sync service is older than that takes
	anything, so:

*	**Name your rig on every `rack` run**, `rack -o id,id`, the start of the
	system id of each of your own test machines. Every other machine is
	then left alone, whatever its platform.

*	**Tasks are not guarded yet.** A guest can `open-task` on our nodes and
	we on theirs. Do not start work on a guest's nodes, and say so if a farm
	or a test would spread there, `lisp-nodes` counts their nodes too. The
	answer, a guest link that carries mail to services and takes no tasks,
	is planned, not built.

*	When a guest is linked, timings and anything that counts the nodes of
	the mesh see their machine as well.

---

## 8. Rules Of Distributed Code (Mandatory)

*	**A run task stays on its machine.** A task started with `+kn_call_run`
	is fenced to the nodes that share the file system of the node asked to
	run it; the kernel never hands one across a link. Within a machine the
	kernel places by load. No speed or power figure for a node goes in the
	kernel, a link or a ping: a farm that should favour a faster machine
	measures the nodes it has, `(lisp-systems)`, `(lisp-nodes system)`, and
	batches for them itself, in Lisp.

*	**The ideal path, and inactivity.** A farm can not know whether a child
	it starts ever runs, gets a job, died or only went out of reach, and a
	child can not know whether it will be given a job or see the courtesy
	quit. So no protocol tries to give either side certainty. The ideal
	path is messages only, the fastest: the farm sees its children start,
	every job is done and replied, each child gets its quit. When anything
	goes wrong, inactivity dissolves the construction, the child's idle
	time on one side and the farm's patience on the other; courtesy
	messages only shorten a wait.

*	Every task times out and goes in the end, none blocks on a mail read
	for ever. A child goes at its orphan time; given nothing in that time
	it takes its parent to have gone, and says nothing. That is not a
	fault to report. A stall that inactivity recovers is the design
	working: look at whether the times fit the case, a test's patience
	against a child's idle time, not for a missing message.
