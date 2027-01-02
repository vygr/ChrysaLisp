# Library and System Primitives

A summary of the system interfaces, class libraries and support modules of
ChrysaLisp, by subject, to skim for what there is: what each area does and
its main calls. Every function and its signature is in the reference,
`docs/reference/functions.md`, made by `make docs`; an area's own page, where
it has one, is named at the end of its section.

*	[System Kernel and Task Management](#system-kernel-and-task-management)

*	[Distributed Messaging (Mail System)](#distributed-messaging-mail-system)

*	[Platform Implementation Interface (PII)](#platform-implementation-interface-pii)

*	[File and Directory Utilities](#file-and-directory-utilities)

*	[File Tree Sync](#file-tree-sync)

*	[Object Store](#object-store)

*	[Storage Service](#storage-service)

*	[Source Service](#source-service)

*	[exFAT and FAT32 Volumes](#exfat-and-fat32-volumes)

*	[GUI System Management](#gui-system-management)

*	[Font, Typeface, and Glyph Operations](#font-typeface-and-glyph-operations)

*	[Canvas, Pixmaps, and Raster Graphics](#canvas-pixmaps-and-raster-graphics)

*	[Picture Files](#picture-files)

*	[Symbol Font](#symbol-font)

*	[Desktop Themes](#desktop-themes)

*	[UI Declarative Tree Builders](#ui-declarative-tree-builders)

*	[Vector Paths and 2D Geometry](#vector-paths-and-2d-geometry)

*	[Number Constants](#number-constants)

*	[3D Mathematics, Meshes, and Isosurfaces](#3d-mathematics-meshes-and-isosurfaces)

*	[Turns, Views and Plane Matrices](#turns-views-and-plane-matrices)

*	[Random Numbers of a Seed](#random-numbers-of-a-seed)

*	[Polygon Sets](#polygon-sets)

*	[Physics Worlds, Movers and Collision](#physics-worlds-movers-and-collision)

*	[What Can Be Wrecked](#what-can-be-wrecked)

*	[Bones and Walks](#bones-and-walks)

*	[Navigation, Routes and Paths](#navigation-routes-and-paths)

*	[Motion: Animated Vector Scenes](#motion-animated-vector-scenes)

*	[Race Plans](#race-plans)

*	[The Shader Language](#the-shader-language)

*	[Bolts, Particles, Fires and Planets](#bolts-particles-fires-and-planets)

*	[GPU Compute and Triangles](#gpu-compute-and-triangles)

*	[Renders and the Render Farm](#renders-and-the-render-farm)

*	[Detail, Sub-frames, Sun and Day](#detail-sub-frames-sun-and-day)

*	[The Window of an App a Render Draws](#the-window-of-an-app-a-render-draws)

*	[SQLite Databases](#sqlite-databases)

*	[XML and Markup Parsing](#xml-and-markup-parsing)

*	[Text Buffers, Highlighting, and Regex Search](#text-buffers-highlighting-and-regex-search)

*	[Whiteboard Documents and Boards](#whiteboard-documents-and-boards)

*	[Keyboard Maps](#keyboard-maps)

*	[Task Pools, Pipelines, and Distributed Computing](#task-pools-pipelines-and-distributed-computing)

*	[Watched Runs](#watched-runs)

*	[Rack: One Command on Every Machine](#rack-one-command-on-every-machine)

*	[Neural Networks](#neural-networks)

*	[Streams, Compression, and Archival Formats](#streams-compression-and-archival-formats)

*	[Hashes, Ciphers, and Random Bytes](#hashes-ciphers-and-random-bytes)

*	[Signatures, Key Exchange, and Certificates](#signatures-key-exchange-and-certificates)

*	[Checksums and Hash Trees](#checksums-and-hash-trees)

*	[Big Numbers](#big-numbers)

*	[Command-Line Options Parser](#command-line-options-parser)

*	[Date, Time, and Timezones](#date-time-and-timezones)

*	[Collections Framework](#collections-framework)

*	[Binary Structures, Bitfields, and Enumerations](#binary-structures-bitfields-and-enumerations)

*	[Debug Tools](#debug-tools)

*	[Compiler, Assembler, and Build System](#compiler-assembler-and-build-system)

*	[VP Translators](#vp-translators)

*	[Clipboard Service](#clipboard-service)

*	[Lock Service](#lock-service)

*	[Audio Service](#audio-service)

*	[Tracker Modules and Music](#tracker-modules-and-music)

*	[Films and Coded Sound](#films-and-coded-sound)

*	[Sound Formats, Pipelines, and Voice](#sound-formats-pipelines-and-voice)

*	[Voice Calls](#voice-calls)

*	[Network Stack and Protocols](#network-stack-and-protocols)

*	[Mesh Keys](#mesh-keys)

## System Kernel and Task Management

Tasks started and given their band, and what this machine is, of
`sys/lisp.inc`, which every task has with no import. The natives,
`kernel-stats`, `load-path`, `system-id`, `task-flags`, `task-mbox`,
`task-count`, `task-sleep`, `task-slice`, `task-priority`, `task-apps?`,
`task-server` and `task-place`, are told in `lisp_primitives.md`, Task and
Kernel Management.

*	**`os` / `cpu` / `abi`**: Returns the host's OS, CPU architecture and ABI,
	as the host program says them, `(pii-host)`. On the emulator they are not
	what the boot image is, `(load-path)` has that.

	*	`(os) -> sym`

	*	`(cpu) -> sym`

	*	`(abi) -> sym`

*	**`task-band`**: The band a task runs in, `:bot`, `:app` or
	`:background`. The kernel, the links, the GUI and the bots run strictly
	by band, one before another's always first. Apps and background tasks
	share what is left by time: with both ready the background has 1 part in
	5 of the node, `tk_background_shift` of `sys/task/class.inc`, with one
	waiting the other has all of it. A bot is a task that works by itself for
	others, the Storage services, their tenders and gophers. A background
	task is work done ahead of need, a farm's children making a world a chunk
	at a time.

	*	`(task-band :bot | :app | :background) -> :t`

*	**`task-breathe`**: `(task-slice)`, and for a bot, every 20ms,
	`+bot_work`, a rest of 1ms, `+bot_rest`, of all the bots of the node at
	once, if an app of the node is ready to run, so the apps have a turn. A
	bot gives way only to its own band and those before it. `bot-breathe` is
	the same of a task that knows it is a bot, given the time.

	*	`(task-breathe)`

	*	`(bot-breathe now)`

*	**`task-mboxes`**: Allocates an array containing the task's primary mailbox
	and `size - 1` new disposable mailboxes.

	*	`(task-mboxes size) -> ((task-mbox) [temp_mbox] ...)`

*	**`task-nodeid`**: Extracts the 16-byte `node_id` component from a mailbox
	or the current task.

	*	`(task-nodeid [mbox]) -> nodeid`

*	**`task-started?`**: Did a task start, by the net id `open-child`,
	`open-remote` or `open-pipe` gave for it.

	*	`(task-started? net_id) -> :t | :nil`

*	**`open-task`**: Dispatches a raw task spawn request across the cluster.

	*	`(open-task task node mode key_num reply)`

*	**`open-child`**: Spawns a child task on the local node.

	*	`(open-child task mode) -> net_id`

*	**`open-remote`**: Spawns a task on a specific remote node.

	*	`(open-remote task node mode) -> net_id`

*	**`open-pipe`**: Spawns a series of tasks connected in an execution
	pipeline.

	*	`(open-pipe tasks [modes]) -> ([net_id | 0] ...)`

*	**`net-quiet`**: Waits until the active cluster node count stabilizes across
	successive polls, returning the list of active node IDs.

	*	`(net-quiet [delay_us] [stable_count] [last_cnt]) -> (node_id ...)`

*	**`buf` / `buf-key` / `buf-size` / `buf-get` / `buf-set` / `buf?`**: A
	block of memory the nodes of one machine share, `class/buf/lisp.inc`. The
	one that makes it, all zero, has its key, and mails that to the tasks
	that are to open the same block. The key goes when the maker lets go of
	it, the memory lasts till the last that has it does. Bytes are read and
	written as `obj-get` and `obj-set` have them, at an offset and of a
	`+type_*`.

	*	`(buf size [key]) -> :nil | buffer`

	*	`(buf-get buf offset type) -> val`

	*	`(buf-set buf offset type val) -> buf`

*	**`kept-code-note`**: A line for a terminal as it starts, `""` if there is
	nothing to say: the code kept beside the boot image is of another
	translator, so each function is made again from its VP as it is bound.

	*	`(kept-code-note) -> str`

## Distributed Messaging (Mail System)

Finding a service and asking it, of `sys/lisp.inc`, which every task has with
no import. The natives under them, `mail-mbox`, `mail-declare`, `mail-nodes`,
`mail-enquire`, `mail-poll`, `mail-validate`, `mail-read`, `mail-select`,
`mail-send` and `mail-timeout`, are told in `lisp_primitives.md`, Mailbox,
Networking, and Inter-Process Communication.

*	**`mail-read-timeout`**: Reads a reply message from a mailbox, waiting no
	longer than the time, a second if not said, `:nil` if none came in it.

	*	`(mail-read-timeout mbox [timeout_us]) -> msg | :nil`

*	**`mail-ask`**: A request of a service and what it answers, `:nil` if
	`service` is `:nil` or it says nothing in the time, a second if not said.
	Every service's request starts with the mailbox its answer goes to,
	`(netid reply_id)`, and it is put in here, so a request is made without it.

	*	`(mail-ask service request [timeout_us]) -> :nil | answer`

*	**`mail-entries`**: All that are said as a name, wherever they are: the
	mailbox, the id of its machine in hex, and what it says of itself, commas
	and all. `mail-enquire` gives the same as text, of every name that starts
	so.

	*	`(mail-entries name) -> ((mbox system info) ...)`

*	**`mail-service` / `mail-here`**: The service said as a name to use, the
	one on this node if its task is still there, else one on another node;
	and only the one on this node, the guard of a service or an app there is
	to be one of on a desktop.

	*	`(mail-service name) -> :nil | netid`

	*	`(mail-here name) -> :nil | netid`

*	**`mail-first` / `mail-lowest` / `mail-single`**: The first said as a
	name, wherever it is, and the lowest mailbox of them. A service there is
	to be one of asks `mail-single` each time it wakes, `:nil` if it is the
	one, else the one it is to give way to, the lowest, as two may be started
	at once.

	*	`(mail-first name) -> :nil | netid`

	*	`(mail-lowest name) -> :nil | netid`

	*	`(mail-single name mbox) -> :nil | netid`

*	**`mail-await`**: A service waited for, as `lookup`, a function of none,
	finds it. With a path, one is started on this node, in that mode, if
	there is none at first. `wait` is the most microseconds, with none as
	long as it takes.

	*	`(mail-await lookup [path mode wait]) -> :nil | netid`

*	**`child-said`**: The first a child task is told, what it is to do, ten
	seconds waited for: who started it may be gone before it says.

	*	`(child-said) -> :nil | msg`

*	**`mail-waiting?`**: Mail is waiting in a mailbox now, nothing read. A
	task sent more than it need do keeps what it is asked and does the last
	once none is waiting.

	*	`(mail-waiting? mbox) -> :t | :nil`

## Platform Implementation Interface (PII)

Calls of the host that ask first if it is new enough, and the nodes of this
machine, of `sys/lisp.inc`, which every task has with no import. The natives,
`pii-dirlist`, `pii-fstat`, `pii-read-char`, `pii-write-char`, `pii-remove`,
`pii-chmod`, `pii-time`, `pii-host`, `pii-exit`, `pii-spawn`, `pii-pid`,
`pii-alive`, `pii-cpus` and `pii-memory`, are told in `lisp_primitives.md`,
Platform Implementation Interface.

*	**`host-new?`**: Is the host program of this node `n` or newer, the
	fourth word of `(pii-host)`. What each came in is a `+host_can` of
	`sys/pii/struct.inc`: `+host_can_kill`, `+host_can_tick`,
	`+host_can_rename`, `+host_can_fsync`, `+host_can_post`,
	`+host_can_audio` and `+host_can_pixel_buffers`.

	*	`(host-new? n) -> :t | :nil`

*	**`folder-mode?`**: Is a mode, as `pii-fstat` gives it, a folder's.

	*	`(folder-mode? mode) -> :nil | :t`

*	**`pii-kill`**: Ends a process that can not be asked to go, a node that
	does not answer. `:t` if it was told to end or was not there, `:nil` on a
	host older than `+host_can_kill`.

	*	`(pii-kill pid) -> :t | :nil`

*	**`pii-post`**: A value mailed to a mailbox of this node by the kernel the
	next round of its loop, a long, as the host's own threads say a job is
	done, `src/host/events.h`. A node asleep with nothing to run is woken by
	it at once. `:nil` if too many wait, the mailbox is another node's, or
	the host is older than `+host_can_post`.

	*	`(pii-post mbox value) -> :t | :nil`

*	**`pii-rename`**: A file given another name, a file of that name
	replaced, in one step on the one file system, so a reader finds the old
	or the new, never neither: write whole beside, then rename over. `:nil`
	on a host older than 4, the fourth word of `(pii-host)`.

	*	`(pii-rename path new_path) -> :t | :nil`

*	**`pii-fsync`**: What is written to a file made to reach the disk before
	it returns, so a file a commit wrote is there after a power cut too.
	`:nil` for a path not there, or on a host older than 5, the fourth word
	of `(pii-host)`.

	*	`(pii-fsync path) -> :t | :nil`

*	**`pii-ahead`**: Parts of a file that are to be read soon, where each is
	and how long, told to the system, so the disk brings them side by
	side. They are then read as ever. `:nil` of a host older than 10.

	*	`(pii-ahead path nums) -> :t | :nil`

*	**`node-spawn`**: Starts more nodes on this machine, each linked by
	shared memory to this node and to each other. Gives their process ids.

	*	`(node-spawn [num kind script]) -> (pid ...)`

*	**`node-shape`**: The links of a network of a shape, `:full`, `:ring`,
	`:star`, `:tree`, `:mesh` or `:cube`, each a list of two node numbers.
	`cnt` is the number of nodes, the width of a mesh or a cube, and with
	none it is sized to the machine.

	*	`(node-shape shape [cnt]) -> (total pairs)`

*	**`node-net`**: Makes this node, alone, node 0 of a network of a shape,
	and waits till the nodes are seen. It is what the launch scripts have
	the first node run, `-t` and `-n`.

	*	`(node-net shape [cnt fronts kind script id sid]) -> (pid ...)`

*	**`node-nets`** / **`node-stop`**: The networks added to this machine's
	sessions by name, `(node-net)` with an `id`, and one stopped, all of its
	nodes, its links and the note of it. `nodes -s` and `nodes -x`. With a
	`sid`, 16 characters, the nodes of a `(node-net)` have that as their
	system id and not the machine's, they are a system of their own with
	one link from this node, `nodes -s -o`.

	*	`(node-nets) -> ((id shape total (pid ...) (link ...) file sid) ...)`

	*	`(node-stop id) -> :nil | num`

	*	`(node-note pid) -> file`, where a node leaves the nodes and links it
		started, and `(node-note-lines file) -> ((kind value ...) ...)`

*	**`node-start`**: This node is node 0 of `total`, start the others,
	linked as `pairs` has them. Under the other three.

	*	`(node-start total pairs [fronts kind script net sid]) -> (pid ...)`

*	**`node-link`**: Starts a shared memory link on this node, the node at
	the other end starts one of the same name.

	*	`(node-link name) -> net_id`

*	**`node-auto`**: Sizes the network to this machine. Starts nodes till
	there are `per_cpu` for each processor, default 1, and no more than 32,
	and waits till they are seen.

	*	`(node-auto [per_cpu]) -> (pid ...)`

*	**`node-wait` / `node-leave`**: Waits till so many nodes are seen, ten
	seconds at most; and as this node goes, stops the nodes it started, and
	those they started, unless a desktop or a terminal among them is still
	up, giving how many were told to go.

	*	`(node-wait want)`

	*	`(node-leave) -> :nil | num`

## File and Directory Utilities

Filesystem traversal, dependency analysis, and what an app keeps in files. The
parts of a path, `path-name`, `path-dir`, `path-ext`, `path-stem`,
`path-to-absolute` and `path-to-relative`, and `dir-list` are told in
`lisp_primitives.md`, System, Environment, and Utility Functions.

*	**`files-all`**: Recursively discovers all files matching extensions from a
	root directory.

	*	`(files-all [root exts cut_start cut_end]) -> paths`

*	**`files-all-source`**: The source files of what is built, `files-all` of
	each folder of `+source_roots` and of no other.

	*	`(files-all-source [exts cut_start cut_end]) -> paths`

*	**`path-whole`**: The whole of a path that is from where a file is, `:nil`
	for one that `path-to-absolute` has as an error.

	*	`(path-whole path file) -> :nil | path`

*	**`name-stream` / `name-load` / `name-whole-stream` / `name-size` /
	`name-list` / `name-folder?`**: A name that is a path of the host's, or
	`store:path`, an object of this machine's store, or `store://who/path`,
	one of another's, opened, loaded, sized and listed the same,
	`lib/files/names.inc`. An app that is to take objects of a store as well
	as files opens what it is given by these. A stream of an object is read
	only by the task that made it, `name-whole-stream` is all of it read
	first, for another task to read.

	*	`(name-stream name [mode]) -> :nil | stream`

	*	`(name-load name) -> :nil | str`

	*	`(name-whole-stream name) -> :nil | stream`

	*	`(name-size name) -> :nil | bytes`

	*	`(name-list folder) -> ((name ...) (type ...))`

	*	`(name-folder? name) -> :nil | :t`

*	**`name-in-store` / `name-store-top` / `name-service`**: The path in its
	store of a name, `:nil` for a file of the host, the top of that store,
	`store:` or `store://who/`, and the Storage service it is had of.

	*	`(name-in-store name) -> :nil | path`

	*	`(name-store-top name) -> :nil | top`

	*	`(name-service name) -> :nil | netid`

*	**`file-size` / `size-said`**: How long a file of the host is, 0 if there
	is none, and a length as a person says it, `"146.4 KB"`.

	*	`(file-size path) -> bytes`

	*	`(size-said bytes) -> str`

*	**`file-copy`**: A file of the host written over with what is in another,
	`:t` only if all of it is there.

	*	`(file-copy from to) -> :nil | :t`

*	**`files-dirs`**: Extracts unique directory paths from a list of file paths.

	*	`(files-dirs paths) -> paths`

*	**`files-depends`**: Parses a source file to extract its immediate `include`
	and `import` dependencies.

	*	`(files-depends path [end]) -> paths`

*	**`files-all-depends`**: Resolves the transitive closure of all dependencies
	for a set of files.

	*	`(files-all-depends paths [imps end]) -> paths`

*	**`files-classes-info`**: Builds or loads the cached class database
	(`class_db.tre`).

	*	`(files-classes-info [forced]) -> class_db`

*	**`files-function-info`**: Builds or loads the cached function database
	(`func_db.tre`).

	*	`(files-function-info [class_db]) -> func_db`

*	**`files-all-vp-source`**: Returns all VP source files topologically sorted
	by dependency.

	*	`(files-all-vp-source) -> ordered_files`

*	**`url-ext`**: Path autocompletion helper for command prompts.

	*	`(url-ext url cx [ctx]) -> str`

*	**Cache**, `lib/files/cache.inc`: what an app makes at run time and
	keeps, so it is made the once. On disk in `cache/<app>/`, a file named
	by the hash of what it is and the text of the files whose code makes
	it, so a change to that code finds nothing kept and it is made again,
	then what it is, `(cache-file)`; in a node's memory, an object for all
	its tasks. Made with no lock, written under the lock of the app's
	folder, the folder trimmed to the size the app says, the least lately
	used first, or by a rule of the app's: a file read is written again if
	it was last written more than `*cache_fresh*` seconds before, 600, so
	its time is when it was last used. Space's rocks, Water's stones and
	chunks, Drive's circuit, chunks and cars, Molecule's atoms.

	*	`(cache-made app what sources make keep_most [rank]) -> str`, the
		bytes kept, or made by make, a function of none, and kept;
		keep_most the bytes the app keeps in its folder, and rank, a
		function `(what time size) -> num`, the least let go of first, by
		default the time, the same at every call of it. A
		node trims the folder at its first write and again after each
		share of the quarter of keep_most a trim leaves free, the quarter
		divided among the nodes of the machine, so together they take it
		no further than keep_most. Water and Drive keep 1 GB, Space 256
		MB.

	*	`(cache-imports file) -> paths`, a file and all it imports on
		through, the shaders they load and the natives they bind: the
		sources of what a file's code makes.

	*	`(cache-kept what sources make) -> obj`, `(cache-find what sources)
		-> :nil | obj`, `(cache-keep what sources obj) -> obj`: an object
		kept in the node's memory; `(cache-flush)` lets go of those nothing
		holds.

	*	`(cache-source file) -> str`, the hash of a source file's text, kept
		by the node.

	*	`(cache-key what sources) -> str`, `(cache-file app what sources)
		-> path`, `(cache-what name) -> str`, what a file is by its name,
		`(cache-read file) -> :nil | str`, `(cache-trim folder keep_most
		[spare rank])`, which a writer of
		its own files under `cache/` calls too: the GPU's kernel trials,
		`cache/gpu_ways/`, 64 MB, before a kernel is tried, and Loom's
		sounds, `cache/loom/`, 16 MB, before a WAD's are made.

*	**`config-kept` / `config-keep`**: An app's settings in a `.tre` of
	the user's home, `lib/files/config.inc`, read and written under the
	lock service, what was kept laid over the app's defaults when its
	version is one the app can take, `docs/ai_digest/app_configuration.md`.

	*	`(config-kept file version defaults) -> emap`

	*	`(config-keep file config) -> config`

*	**`files-scan`**: A source file read as its forms' heads and lines.

	*	`(files-scan path [end heads]) -> ((kind line name ...) ...)`

*	**`format-group`**: Indices as runs, for a listing, `"r"` of `(1 2 3 5)`
	as `("r1-r3" "r5")`.

	*	`(format-group prefix indices) -> (str ...)`

*	**`zip-list` / `zip-find` / `zip-read` / `zip-write`**: A zip archive's
	entries, one found, by its name or how its name ends, and read out to a
	stream, and an archive made of files, `((name data) ...)`.

	*	`(zip-list data) -> :nil | ((name method packed full at crc) ...)`

	*	`(zip-find entries name) -> :nil | entry`

	*	`(zip-read data entry out) -> :nil | :t`

	*	`(zip-write out files [stamp]) -> :nil | count`

## File Tree Sync

A tree of files made the same on another machine, comparing the hash trees of
the two and sending only what differs, as mail to the `*Sync` service of the
other. `cmd/sync.lisp` is the command.

*	**`sync-push`**: The tree a sync service has made the same as the one
	under root, or only checked, or with what is only there removed.

	*	`(sync-push svc root rules_text [check remove kept no_modes
		herd_only]) -> :nil | :old | :refused | (sent byte_count removed failed
		send gone remoded)`

*	**`sync-services`**: The machines that will take a sync.

	*	`(sync-services [name]) -> ((mbox system_id machine root) ...)`

*	**`sync-root` / `sync-tell` / `sync-hear`**: The top hash of the other
	side, and a message to and an answer from a service.

	*	`(sync-root svc rules_text [no_modes wait]) -> :nil | :old | hash`

*	**`sync-tree` / `sync-list` / `sync-top` / `sync-walk` /
	`sync-file-hash`**: This side's tree of hashes, its files with size, hash
	and mode, its top hash, its paths, and one file's hash.

	*	`(sync-tree root rules [kept no_modes live]) -> tree`

	*	`(sync-list root rules [kept live]) -> ((path size hash mode) ...)`

	*	`(sync-top root [kept]) -> hash`

*	**`sync-rules` / `sync-rules-text` / `sync-own-rules` / `sync-ignored?` /
	`sync-seg?`**: What is left out, by rules in the form of a `.gitignore`.

	*	`(sync-rules text) -> rules`

	*	`(sync-ignored? rules segs is_dir) -> :nil | :t`

*	**`sync-from` / `sync-named` / `sync-of?`**: Who takes a sync from whom,
	the machines named in `sync_from`, or the herd of trees at a waypoint.

	*	`(sync-from node said root kept me [named herd_only]) -> :rig |
		:herd | :no`

*	**`sync-waypoint` / `sync-waypoint-text` / `sync-clean` / `sync-kept`**:
	The waypoint commit a tree is at, and whether it is still exactly that.

	*	`(sync-clean root [kept top]) -> :nil | (commit time top)`

*	**`sync-safe?` / `sync-inside?` / `sync-kind` / `sync-prune` /
	`sync-no-modes?`**: Path checks, kinds, and the pruning of folders left
	empty.

Detail: `docs/ai_digest/sync.md`.

## Object Store

The store one Storage service member keeps on an exFAT volume: blocks named by
their SHA-256, objects as manifests of blocks, and a path map with version
vectors that members merge. Nothing in it knows of mail; `service/storage/`
does that.

*	**`store-make` / `store-open` / `store-close` / `store-resize` /
	`store-cluster-shift`**: A new store on a new volume, one opened, closed,
	or moved to a volume of another size.

	*	`(store-make path | stream size id member [block_size label copies])
		-> :nil | :t`

	*	`(store-open path | stream member [going]) -> :nil | :stopped |
		store`

	*	`(store-close store) -> :nil`

*	**`store-put` / `store-get` / `store-read` / `store-delete` /
	`store-rename`**: An object written to a path, read whole or in part,
	deleted and renamed, each write provided the path is now what the
	writer says, `[from]`.

	*	`(store-put store path data [from]) -> (:ok entry) | (:stale entry) |
		(:full :nil)`

	*	`(store-get store path) -> :nil | data`

	*	`(store-read store path offset len) -> :nil | data`

	*	`(store-delete store path [from]) -> (:ok entry) | (:stale entry) |
		(:none :nil)`

*	**`store-commit` / `store-commit-root` / `store-cut` / `store-sets`**: A
	path set to an object of blocks already kept, data cut into blocks, many
	paths set at once.

	*	`(store-commit store path names size [from]) -> (:ok entry) |
		(:stale entry) | (:full :nil) | (:missing names)`

*	**`store-find` / `store-stat` / `store-now` / `store-list` /
	`store-entries` / `store-info`**: The entry of a path, the object it is
	now, the entries under a prefix, and counts with the room left.

	*	`(store-list store [prefix deleted]) -> (entry ...)`

	*	`(store-info store) -> (objects blocks free)`

*	**`store-walk` / `store-fold`**: An object read a block at a time
	through a function.

	*	`(store-fold store path state step) -> :nil | (state)`

*	**`store-block-put` / `store-block-get` / `store-block-has?` /
	`store-block-drop` / `store-blocks` / `store-held` / `store-block-file` /
	`store-names`**: Blocks by name, and names, 32 bytes each, taken out of a
	str that has so many from a place in it.

	*	`(store-names data at count) -> (name ...)`

	*	`(store-block-put store data) -> :nil | name`

	*	`(store-block-get store name) -> :nil | data`

*	**`store-manifest` / `store-manifest-make` / `store-manifest-walk` /
	`store-manifest-read` / `store-manifest-text` / `store-tree-text`**:
	Manifests, the block lists of objects, a tree of them for a big one.

	*	`(store-manifest store hash [parts]) -> :nil | (size names tree)`

*	**`store-members` / `store-join` / `store-meet` / `store-digest` /
	`store-keeps` / `store-most?` / `store-other-name` / `store-seen`**:
	Members, and one member's path map merged with another's.

	*	`(store-meet store entries [later]) -> (changed ...)`

	*	`(store-digest store) -> hash`

*	**`store-since` / `store-at` / `store-later` / `store-save` /
	`store-save-begin` / `store-save-step` / `store-save-finish` /
	`store-save-busy?`**: The changes since a count, and the path map written
	back, at once or a step at a time.

	*	`(store-since store [at]) -> (entry ...)`

*	**`store-copies` / `store-rank` / `store-holders` / `store-share` /
	`store-share-now` / `store-wanted` / `store-plan-step` /
	`store-plan-busy?` / `store-plan-forget`**: How many members keep an
	object, which ones keep a block, and this member's share.

	*	`(store-copies store path [copies]) -> :nil | num | (:ok entry) |
		(:none :nil)`

	*	`(store-share store among) -> (wants extras)`

*	**`store-pin` / `store-pinned?` / `store-pins-missing` /
	`store-pinned-lines` / `store-pinned-take` / `store-pinned-by`**: Paths
	this member holds all of, and what of them is still to come.

	*	`(store-pin store prefix [off]) -> store`

*	**`store-snapshot` / `store-snapshots` / `store-restore` /
	`store-snapshot-drop` / `store-snapshot-name?` / `store-snap-begin` /
	`store-snap-step` / `store-snap-end`**: Snapshots of the paths under a
	prefix, kept under `+store_snapshots`, and paths set back to one.

	*	`(store-snapshot store name [prefix]) -> :nil | count`

	*	`(store-restore store name [prefix]) -> :nil | (restored newer)`

*	**`store-sweep` / `store-check` and their `-begin` / `-step` / `-end` /
	`-busy?`**: Blocks no object uses let go of, how many, and blocks that do
	not match their names found, or with mend let go of too. At once, or a
	step at a time till a time, a step `:t` if there is more to do and the
	end giving what the whole gives.

	*	`(store-sweep store) -> num`

	*	`(store-sweep-step store [until]) -> :nil | :t`

	*	`(store-check store [mend]) -> (name ...)`

	*	`(store-check-begin store [mend])`

*	**`store-vv-bump` / `store-vv-cmp` / `store-vv-merge` / `store-vv-count`
	/ `store-vv-total` / `store-vv-text` / `store-vv-read`**: Version
	vectors.

	*	`(store-vv-cmp a b) -> :same | :after | :before | :apart`

*	**`store-entry-line` / `store-entry-read` / `store-journal-write`**: An
	entry of the path map as a line and back, and the journal on the volume.

*	**Constants**: `+store_block_size`, `+store_copies`,
	`+store_manifest_names`, `+store_folder_blocks`, and the fields of an
	entry `+store_entry_path` to `+store_entry_copies`.

Detail: `docs/ai_digest/storage_service.md`.

## Storage Service

What a task asks of a Storage service, `service/storage/app.inc`, which keeps
one member of an object store. A call takes the service as `svc`, this
system's own if it is not given. What is written says how it went,
`(:ok entry)`, `(:stale entry)` if the path is not what the writer said it
was, `(:full :nil)`, `(:none :nil)`, or `(:lost :nil)` if nothing was
answered. An entry has the `+store_entry_*` fields. `storage` is the command.

*	**`storage-service` / `storage-service-on` / `storage-service-of` /
	`storage-stores`**: The service of this system, that of another machine
	by the start of its system id, that of a store by its id or of one of its
	machines, and each store of the mesh by one member that is up.

	*	`(storage-service [name]) -> :nil | netid`

	*	`(storage-service-on system) -> :nil | netid`

	*	`(storage-service-of who [name group]) -> :nil | netid`

	*	`(storage-stores [name group]) -> ((id svc member) ...)`

*	**`storage-put` / `storage-put-stream` / `storage-put-file`**: A path set
	to an object of some data, of what is read from a stream, or of a file of
	the host, provided it is now the object `from`, `""` for none. Only the
	blocks the service has not got are sent. `tick`, `(tick byte_count)`, is
	told of the bytes read as it goes, and gives `:nil` to stop.

	*	`(storage-put path data [from svc]) -> (:ok entry) | (:stale entry)
		| (:full :nil) | (:lost :nil)`

	*	`(storage-put-stream path stream [from svc tick]) -> (:ok entry) |
		(:stale entry) | (:full :nil) | (:lost :nil) | (:stopped :nil)`

	*	`(storage-put-file path file [from svc tick]) -> (:ok entry) |
		(:stale entry) | (:full :nil) | (:lost :nil) | (:none :nil) |
		(:stopped :nil)`

*	**`storage-get` / `storage-read` / `storage-get-file` /
	`storage-stream`**: All of an object, part of it, all of it to a file of
	the host, and it as a stream, to read or to write, a block at a time, so
	of any size. One written is the object once it is flushed or let go of.

	*	`(storage-get path [svc]) -> :nil | data`

	*	`(storage-read path offset len [svc]) -> :nil | data`

	*	`(storage-get-file path file [svc tick]) -> (:ok byte_count) |
		(:none :nil) | (:lost :nil) | (:host :nil) | (:stopped :nil)`

	*	`(storage-stream path [mode svc ahead]) -> :nil | stream`

*	**`storage-stat` / `storage-list` / `storage-info` /
	`storage-same-file?`**: What a path is now, the paths that begin so, what
	the store is, an Emap of `:id :member :members :block_size :copies
	:objects :blocks :free :pins`, and whether an object is what is in a file
	of the host, how long that is.

	*	`(storage-stat path [svc]) -> :nil | entry`

	*	`(storage-list [prefix svc]) -> :nil | (entry ...)`

	*	`(storage-info [svc]) -> :nil | emap`

	*	`(storage-same-file? path file [svc]) -> :nil | byte_count`

*	**`storage-delete` / `storage-rename` / `storage-copies` /
	`storage-copy-object`**: An object taken away, given another path in one
	step with nothing copied, how many members are to keep it asked or set, 0
	as many as the store says, and one copied from the store of one service
	to that of another, only the blocks it has not got.

	*	`(storage-delete path [from svc]) -> (:ok entry) | (:stale entry) |
		(:none :nil) | (:lost :nil)`

	*	`(storage-rename from to [was svc]) -> (:ok entry) | (:stale entry) |
		(:none :nil) | (:lost :nil)`

	*	`(storage-copies path [copies svc]) -> :nil | num | (:ok entry) |
		(:none :nil) | (:lost :nil)`

	*	`(storage-copy-object from to src dst [was tick]) -> (:ok entry) |
		(:stale entry) | (:full :nil) | (:lost :nil) | (:none :nil) |
		(:stopped :nil)`

*	**`storage-pin` / `storage-pins-missing` / `storage-pinned-by`**: This
	member holds all of every object under a prefix, or with `off` no longer
	does; the blocks of them still to come, and the members that have a path
	pinned.

	*	`(storage-pin prefix [off svc]) -> :nil | (prefix ...)`

	*	`(storage-pins-missing [svc]) -> :nil | (name ...)`

	*	`(storage-pinned-by path [svc]) -> :nil | (member ...)`

*	**`storage-seen` / `storage-wait`**: How many members are known to have
	what a path is now, of how many; and most of them, or `want`, waited for,
	10 seconds if not said. A writer that must not have its write set aside
	waits, and takes `:nil` as not written.

	*	`(storage-seen path [svc]) -> :nil | (seen members)`

	*	`(storage-wait path [wait want svc]) -> :nil | (seen members)`

*	**`storage-walk` / `storage-walk-send` / `storage-walk-answer`**: A
	gopher sent to an object: a function, quoted, `'(lambda (state data at
	count) ... (list state next))`, goes to the blocks one at a time where
	they are kept, carrying its state, and what it has at the end comes back
	with its trail, the members it was at. Sent and not waited for, many can
	be out at once.

	*	`(storage-walk path state visit [at wait svc]) -> :nil | (state
		trail)`

	*	`(storage-walk-send path state visit [at svc]) -> :nil | mbox`

	*	`(storage-walk-answer mbox [wait]) -> :nil | (state trail)`

*	**`gopher-bytes` / `gopher-lines` / `gopher-count` / `gopher-checksum` /
	`gopher-longest` / `gopher-head`**: Gophers to send,
	`service/storage/gophers.inc`, each what one sets out with: how many
	bytes, line ends or of a word, the bytes added up, the longest line, the
	first bytes. `gopher-fold` works one out here, to check it against.

	*	`(gopher-count word) -> (state visit)`

	*	`(gopher-head n) -> (state visit)`

	*	`(gopher-fold gopher data size) -> state`

*	**`storage-snapshot` / `storage-snapshots` / `storage-restore` /
	`storage-snapshot-drop`**: A snapshot of the objects under a prefix, no
	block copied, the snapshots there are, paths set back to one, and one let
	go of.

	*	`(storage-snapshot name [prefix svc]) -> :nil | count`

	*	`(storage-snapshots [svc]) -> :nil | ((name count) ...)`

	*	`(storage-restore name [prefix svc]) -> :nil | (restored newer)`

	*	`(storage-snapshot-drop name [svc]) -> :nil | count`

*	**`storage-sweep` / `storage-check` / `storage-volume-check` /
	`storage-resize`**: Blocks no object is made of let go of, how many,
	those that are not what their names say, what is wrong with the volume, a
	line each, and the store put on a volume of another size, the file it is
	in then.

	*	`(storage-sweep [svc]) -> :nil | num`

	*	`(storage-check [mend svc]) -> :nil | (name ...)`

	*	`(storage-volume-check [svc mend]) -> :nil | (line ...)`

	*	`(storage-resize megabytes [svc]) -> :nil | path`

*	**`storage-start` / `storage-join` / `storage-stop` /
	`storage-stop-here`**: A service started to keep the store in a file of
	the host, one made there if a `:size` is given; the store of this machine
	started, made if there is none; a service put its store away and gone,
	and each of this node's.

	*	`(storage-start image [:size bytes :id str :name str :block bytes
		:force :t :group str :member str :tick us :grace us :copies num
		:node node :wait s :stop mbox]) -> :nil | netid`

	*	`(storage-join [image size id copies force wait stop]) -> :nil |
		netid`

	*	`(storage-stop [svc]) -> :nil | :t`

	*	`(storage-stop-here) -> (netid ...)`

*	**`storage-members` / `storage-retire` / `storage-state`**: Who the
	members of the store are meant to be, changed by `"+id"` or `"-id"`, one
	retired by the start of its id, and what a member is, an Emap of
	`:member :store :digest :members :retired :cut :tender`.

	*	`(storage-members [change svc]) -> :nil | (member ...)`

	*	`(storage-retire start [svc]) -> (:ok member ...) | (:none) | (:many
		id ...) | :nil`

	*	`(storage-state [svc]) -> :nil | emap`

*	**`storage-member` / `storage-member-save` / `storage-member-travels` /
	`storage-member-forget` / `storage-user-pin`**: What this machine was told
	when it was made a member, kept, whether it is one that is taken away
	from the others, that let go of, and on one that travels the area of the
	user pinned.

	*	`(storage-member [file]) -> :nil | emap`

	*	`(storage-member-save image size [id copies file travels])`

	*	`(storage-member-travels travels [file]) -> :nil | :t`

	*	`(storage-user-pin [svc file]) -> :nil | prefix`

*	**`storage-key-id` / `storage-claim` / `storage-unclaim`**: The id of the
	store of the mesh this machine is of, made from its key, and the store in
	a file claimed for this process to serve, by a note beside it.

	*	`(storage-key-id [file]) -> :nil | id`

	*	`(storage-claim image) -> :nil | :t`

*	**`storage-record-run` / `storage-record-seed` /
	`storage-record-members`**: What every member of a group does, each line
	given to a function as it comes, till a time or a mail to `stop`; what
	each has already, as the lines a recording from the start would have
	left; and the services of the group.

	*	`(storage-record-run write until [group stop]) -> lines`

	*	`(storage-record-seed write [group]) -> lines`

	*	`(storage-record-members [group]) -> (netid ...)`

*	**`storage-send` / `storage-ask`**: One thing asked of a service, a
	`+storage_type_*` and its body, not waited for or waited for, what the
	calls above are made of.

	*	`(storage-send svc type [body]) -> mbox`

	*	`(storage-ask svc type [body wait]) -> :nil | answer`

*	**`scene-list` / `scene-run`**: The scenes of `tests/storage/`, each a
	store of its own a thing is done to and checked, and one run, each line
	it says given to `say`, `service/storage/scene.inc`. A scene is written
	with the other `scene-` calls of that file.

	*	`(scene-list) -> ((name what) ...)`

	*	`(scene-run name say [record wait]) -> :nil | (passed failed)`

Detail: `docs/ai_digest/storage_service.md`.

## Source Service

A Lisp task sent to run on another machine reads its files, Lisp and native,
from the system that sent it, by that system's `@Source`,
`service/source/app.inc`. The node it runs on needs none of them.

*	**`source-task`**: What to open, with `open-task` and the rest, in place
	of the path of a Lisp file, for it to run on any node of the mesh with
	what it imports read from here. The path itself if there is no
	`@Source`.

	*	`(source-task path) -> task`

*	**`source-stream`**: A file of a system as a stream, by the system's id in
	hex and its `@Source`: a file stream on that system, else this one's
	`@Source` asked, once, for the file and all it imports.

	*	`(source-stream sid svc path) -> :nil | stream`

*	**`source-here` / `source-service` / `source-ask`**: This system's
	`@Source`, started if it has none, or only looked for, and a file's text
	from one.

	*	`(source-here) -> netid`

	*	`(source-service) -> :nil | netid`

	*	`(source-ask svc path [wait]) -> :nil | text`

*	**`source-import` / `source-waypoint`**: What a task that was sent runs
	first, so its imports and natives come from its own system, and the
	commit an installed system is at, `:nil` if a make has built since. Two
	systems at the same one ask each other for nothing.

	*	`(source-import sid svc [wp])`

	*	`(source-waypoint) -> :nil | commit`

Detail: `docs/ai_digest/source_service.md`.

## exFAT and FAT32 Volumes

File systems read from, and for exFAT written to, a volume: a host file that
is the image of a disk, or the disk, with none of the host's own file system
code. A volume is an environment; an entry is `(name dir size start no_fat
index count)`.

*	**`exfat-mount` / `exfat-format` / `exfat-cluster-shift`**: A volume
	opened, or a new one made.

	*	`(exfat-mount path | stream) -> :nil | vol`

	*	`(exfat-format path | stream size [label cluster_shift]) -> :nil |
		:t`

*	**`exfat-find` / `exfat-list` / `exfat-load` / `exfat-walk`**: An entry
	by path, a directory's entries, a file's data, every entry below a path.

	*	`(exfat-find vol path) -> :nil | (name dir size start no_fat index
		count)`

	*	`(exfat-list vol path) -> :nil | ((name dir size start no_fat index
		count) ...)`

	*	`(exfat-load vol path) -> :nil | str`

	*	`(exfat-walk vol path fnc) -> vol`

*	**`exfat-save` / `exfat-mkdir` / `exfat-delete` / `exfat-rename`**: A
	file written, a directory made, an entry deleted or moved.

	*	`(exfat-save vol path data) -> :nil | :t`

	*	`(exfat-mkdir vol path) -> :nil | :t`

	*	`(exfat-delete vol path) -> :nil | :t`

	*	`(exfat-rename vol from to) -> :nil | :t`

*	**`exfat-begin` / `exfat-end` / `exfat-flush` / `exfat-sync`**: Writes
	grouped, and what is cached written to the device.

	*	`(exfat-begin vol) -> vol`

	*	`(exfat-end vol) -> vol`

*	**`exfat-free` / `exfat-read` / `exfat-write` / `exfat-alloc`**: Bytes
	free, raw bytes of the volume, clusters taken.

	*	`(exfat-free vol) -> bytes`

*	**`exfat-check` / `exfat-check-begin` / `exfat-check-step` /
	`exfat-check-end` / `exfat-check-busy?`**: The volume checked, a line for
	each thing wrong, and with mend put right, at once or a step at a time.

	*	`(exfat-check vol [mend]) -> (line ...)`

	*	`(exfat-check-begin vol [mend])`

	*	`(exfat-check-step vol [until]) -> :nil | :t`, `:t` if there is more
		to do

	*	`(exfat-check-end vol) -> :nil | (line ...)`

*	**`exfat-dir` / `exfat-path` / `exfat-entries` / `exfat-chain` /
	`exfat-data` / `exfat-split` / `exfat-cluster-size` /
	`exfat-cluster-offset` / `exfat-upcase-table` / `fs-walk` /
	`fs-bit-run`**: Lower level helpers, and the native that finds a run of
	clear bits. How big a cluster is, and where one is on the device, are of
	a FAT32 volume too.

	*	`(exfat-cluster-size vol) -> bytes`

	*	`(exfat-cluster-offset vol cluster) -> offset`

*	**`fat32-mount` / `fat32-find` / `fat32-list` / `fat32-load` /
	`fat32-walk`**: FAT32 read only, as the boot partition of a Raspberry Pi
	has it, giving entries as exFAT does; `fat32-dir`, `fat32-path`,
	`fat32-entries`, `fat32-chain` and `fat32-data` below them.

	*	`(fat32-mount path | stream) -> :nil | vol`

	*	`(fat32-load vol path) -> :nil | str`

Detail: `docs/ai_digest/storage_design_notes.md`.

## GUI System Management

Host window event handling, compositor interaction, and RPC management.

*	**`gui-info`**: Queries the mouse coordinates and dimensions of the display.

	*	`(gui-info) -> (mouse_x mouse_y screen_width screen_height)`

*	**`gui-init`**: Initializes the GUI compositor with a root view object.

	*	`(gui-init screen) -> screen`

*	**`gui-deinit`**: Shuts down the GUI subsystem.

	*	`(gui-deinit) -> :nil`

*	**`gui-update`**: Prompts the compositor to execute layout, damage clipping,
	and rendering.

	*	`(gui-update mouse_x mouse_y flags) -> :nil`

*	**`gui-event`**: Polls the host OS event queue for pending mouse, keyboard,
	or window events.

	*	`(gui-event) -> :nil | event_string`

*	**`gui-read-screen`**: A rectangle of what the GUI of this node last drew,
	pixels of 32 bits, blue green red alpha, `:nil` with no GUI here.

	*	`(gui-read-screen x y w h) -> :nil | str`

*	**`action-msg` / `gui-pointer-kind` / `button-bit`**: An action event made
	for the id of a view, or an event of an app's; the kind of the pointer of
	a pointer event; and the `+button_*` bit of a mouse button from its
	number, 1 on.

	*	`(action-msg target_id source_id) -> msg`

	*	`(gui-pointer-kind event) -> :mouse | :pen | :eraser | :touch`

	*	`(button-bit num) -> bit`

*	**`gui-rpc` / `gui-ask`**: One thing asked of the GUI, a
	`+gui_rpc_type_*`: of this node's and of a view, which it gives, or of a
	GUI's service with what goes after it, giving what it answers.

	*	`(gui-rpc view cmd) -> :nil | view`

	*	`(gui-ask service type [body view timeout_us]) -> :nil | answer`

*	**`gui-tree-rpc` / `gui-locate-rpc` / `gui-at-rpc` /
	`gui-owners-rpc`**: The tree of widgets of the window whose title has
	`title` in it, as `ui-save` writes it, or of the first in it whose `key`
	is `value`; where that is on the screen, and the part of it that can be
	seen; the title of the window at a place; and the task that has each
	window, the front one first. An answer that is a str says why there is
	none. `widgets` and `grab` are commands that use them.

	*	`(gui-tree-rpc [title key value depth keys]) -> :nil | why | text`

	*	`(gui-locate-rpc [title key value front]) -> :nil | why | (x y w h
		sx sy sw sh)`

	*	`(gui-at-rpc x y) -> :nil | str`

	*	`(gui-owners-rpc) -> :nil | (owner ...)`

*	**`gui-grab-rpc` / `gui-input-rpc` / `gui-wait`**: The pixels now of a
	window, of all the screen, or of an area, `(x y w h)` or `"mouse w h"`;
	`+gui_event` structs given to the GUI as if from the mouse and keyboard;
	and one of these asks again and again, for so many seconds, while there
	is no such window yet.

	*	`(gui-grab-rpc [title area]) -> :nil | why | (w h pixels)`

	*	`(gui-input-rpc events) -> :nil | :t`

	*	`(gui-wait ask secs) -> answer`

*	**`gui-theme-rpc`**: Tells the GUI the theme of the desktop is now this
	one, and it tells every window.

	*	`(gui-theme-rpc name) -> :nil | name`

*	**`gui-add-front-rpc` / `gui-add-back-rpc`**: Adds a view to the front or
	back of the compositor hierarchy.

	*	`(gui-add-front-rpc view) -> view`

	*	`(gui-add-back-rpc view) -> view`

*	**`gui-sub-rpc`**: Removes a view from the compositor hierarchy.

	*	`(gui-sub-rpc view) -> view`

*	**`gui-logout-rpc` / `gui-quit-rpc`**: Every app closed, and the login
	started again, or the desktop ended.

	*	`(gui-logout-rpc) -> :nil`

	*	`(gui-quit-rpc) -> :nil`

*	**`view-locate`**: Where a view of a size goes about the pointer,
	`:center`, or with its `:top`, `:left`, `:bottom` or `:right` there, as
	far as the screen lets it.

	*	`(view-locate w h [flag edge]) -> (x y w h)`

*	**`view-fit` / `view-room`**: A place and size made to fit the screen,
	with `edge` so much of each side free to be off it; and a view, with `fw`
	by `fh` round it, as big as the screen has room for, of its own shape and
	no bigger than asked.

	*	`(view-fit x y w h [edge]) -> (x y w h)`

	*	`(view-room w h fw fh [screen]) -> (w h)`

*	**`window-action`**: What a window runs an action by, for an app with no
	`dispatch-action` of its own: an error in it is told of and the app goes
	on.

	*	`(window-action func [arg ...]) -> val | :t`

## Font, Typeface, and Glyph Operations

Loading, rendering, and rasterizing `.ctf` (ChrysaLisp Typeface) vector fonts.

*	**`create-font`**: Loads a `.ctf` font at a specified pixel size.

	*	`(create-font name pixels) -> font`

*	**`font-info`**: Returns the font typeface name and pixel height.

	*	`(font-info font) -> (name pixels)`

*	**`font-glyph-paths`**: Generates 2D vector path outlines for a string of
	glyphs.

	*	`(font-glyph-paths font str) -> (path ...)`

*	**`font-glyph-ranges`**: Returns the Unicode code point ranges supported by
	the font.

	*	`(font-glyph-ranges font) -> ((start end) ...)`

*	**`font-glyph-bounds`**: Calculates the pixel dimensions required to render
	a string.

	*	`(font-glyph-bounds font str) -> (width height)`

*	**`font-sym-texture`**: Renders and caches an anti-aliased GPU texture for a
	given symbol.

	*	`(font-sym-texture font sym) -> texture`

## Canvas, Pixmaps, and Raster Graphics

Raster image loading, format conversion, and 2D canvas drawing operations.

*	**`pixmap-as-argb`**: Converts a pixmap's pixels from premultiplied alpha to
	standard ARGB.

	*	`(pixmap-as-argb pixmap) -> pixmap`

*	**`pixmap-to-argb32` / `pixmap-from-argb32`**: Pixel format conversion.

	*	`(pixmap-to-argb32 pixel type) -> argb32`

	*	`(pixmap-from-argb32 pixel type) -> pixel`

*	**`pixmap-read` / `pixmap-write`**: Stream I/O for raw pixmap pixel data.

	*	`(pixmap-read pixmap stream type) -> :nil | pixmap`, of type 32 one
		read of all the pixels, of any other a pixel at a time

	*	`(pixmap-write pixmap stream type) -> pixmap`

*	**`pixmap-shared` / `pixmap-key` / `pixmap-buf` / `pixmap-attach`**: A
	pixmap of 32 bits with its pixels in memory the nodes of this machine
	share, made with a key of 0, opened by the key of one that was; its key,
	0 if its pixels are its own; its `buf`; and the pixmap of a key kept in a
	list of the caller's, found again only when the key or the size changes.

	*	`(pixmap-shared width height key) -> :nil | pixmap`

	*	`(pixmap-key pixmap) -> 0 | key`

	*	`(pixmap-buf pixmap) -> :nil | buf`

	*	`(pixmap-attach held width height key) -> :nil | pixmap`

*	**`pixmap-clear`**: A box of a pixmap set to a color, not laid over what
	is there, so 0 makes it clear.

	*	`(pixmap-clear pixmap argb x y w h) -> pixmap`

*	**`canvas-info`**: Inspects image headers without loading the full bitmap.

	*	`(canvas-info file) -> (width height type) | (-1 -1 -1)`

*	**`canvas-load` / `canvas-save`**: Loads or saves an image canvas, its
	kind by the name of its file, its bytes read from a stream if given. The
	flags are of `+load_flag_*`: `shared`, kept by name for the node,
	`nodes`, its pixels in shared memory, `noswap`, not made a texture, and
	`free`, its pixmap let go of once it is one.

	*	`(canvas-load file flags [swap_mode stream]) -> :nil | canvas`

	*	`(canvas-save canvas file type [optional ...]) -> :nil | canvas`

*	**`canvas-loader` / `canvas-loader-of` / `canvas-new`**: Files whose names
	end so are read and written by these functions, the loader of a file, and
	the canvas a loader reads a picture into, its pixels shared between nodes
	if `canvas-load` was asked for that.

	*	`(canvas-loader ext info load [save])`

	*	`(canvas-loader-of file) -> :nil | (ext info load save)`

	*	`(canvas-new width height) -> canvas`

*	**`Canvas` / `Canvas-pixmap`**: A canvas of a size, or of a pixmap there
	is. It is drawn on with `:plot`, `:fbox` and `:fpoly` in the color or
	the gradient of `:set_color`, `:set_linear` and `:set_radial`, and shown
	by `:swap`. With `+canvas_flag_free` it is only ever shown, and has no
	pixmap.

	*	`(Canvas width height [scale flags]) -> canvas`

	*	`(Canvas-pixmap pixmap) -> canvas`

*	**`canvas-shared` / `canvas-key` / `canvas-attach`**: A canvas with its
	pixels in memory the nodes of this machine share, its key, and the canvas
	of a key, kept as `pixmap-attach` keeps a pixmap.

	*	`(canvas-shared width height scale [key]) -> :nil | canvas`

	*	`(canvas-key canvas) -> 0 | key`

	*	`(canvas-attach held width height scale key [flags]) -> :nil |
		canvas`

*	**`canvas-target`**: The texture of a canvas, made one the GPU can draw
	triangles into, for a frame to name. It is of a canvas that is not on
	show, `(. canvas :exchange that)` puts it there when the frame is whole.
	0 on a node with no GUI.

	*	`(canvas-target canvas) -> 0 | handle`

*	**`canvas-clip` / `canvas-clip-runs` / `canvas-clip-bounds` /
	`canvas-clip-merge` / `canvas-clip-blur`**: A clip of any shape, as SVG
	has it. A fill is recorded, kind 2 into a nums, made a run set, two of
	them made one by `:and` or `:or`, blurred, and put on the canvas, kind 1,
	so what is drawn after is kept to it. Kind 0 takes it off.

	*	`(canvas-clip canvas kind data) -> canvas`

	*	`(canvas-clip-runs rec) -> runs`

	*	`(canvas-clip-bounds runs) -> :nil | (x y x1 y1)`

	*	`(canvas-clip-merge a b op) -> runs`

	*	`(canvas-clip-blur runs sx sy [clip]) -> runs`

*	**`canvas-brighter` / `canvas-darker`**: Computes highlighted and shaded
	color variants.

	*	`(canvas-brighter col) -> col`

	*	`(canvas-darker col) -> col`

	Each is half way, to white or to black. `canvas-tint` and `canvas-shade`
	are a quarter of the way, the edges of a panel are those.

	*	`(canvas-tint col) -> col`

	*	`(canvas-shade col) -> col`

*	**`canvas-flush`**: Purges unused shared pixmaps from the cache.

	*	`(canvas-flush)`

*	**`texture-metrics` / `texture-sized`**: Returns the dimensions and handle
	of a GPU texture, or the texture itself and its size, which is what
	`(. view :ctx_blit)` is given.

	*	`(texture-metrics texture) -> (handle width height)`

	*	`(texture-sized texture) -> (texture width height)`

## Picture Files

The loaders and savers of `lib/image/`. Each registers itself with
`canvas-loader` by the file's ending, so `canvas-load`, `canvas-info` and
`canvas-save` pick it. Each takes a stream, and its `-info` gives
`(width height type) | (-1 -1 -1)` without reading the pixels.

*	**`PNG-info` / `PNG-load` / `PNG-save`**: PNG, grey, colour or palette,
	with alpha or not, 1 to 16 bits, not interlaced, read as a pipeline of
	tasks on the node.

	*	`(PNG-load stream) -> :nil | canvas`

	*	`(PNG-save canvas stream) -> canvas`

*	**`png-idat` / `png-unfilter` / `png-rows` / `png-chunks`**: The stages
	of that pipeline, a stream to a stream each.

*	**`JPG-info` / `JPG-load`**: JPEG, baseline and progressive, grey or
	Y Cb Cr of any sampling.

	*	`(JPG-load stream) -> :nil | canvas`

*	**`jpg-decode` / `jpg-progressive` / `*jpg_k*` / `*jpg_kflat*` /
	`+jpg_zigzag`**: The decoders of a scan, and the tables they share.

*	**`CPM-info` / `CPM-load` / `CPM-save` / `cpm-bits`**: ChrysaLisp's own
	pixmap format, saved with run length or LZ4 packing, and the bits a pixel
	of a format takes in the stream, 16 for one of 12 or 15.

	*	`(CPM-save canvas stream type [rle lz4 ident]) -> canvas`

	*	`(cpm-bits format) -> bits`

*	**`TGA-info` / `TGA-load` / `TGA-save`**: Truevision TGA.

	*	`(TGA-save canvas stream type) -> canvas`

*	**`SVG-info` / `SVG-load`**: SVG drawn to a canvas, scaled, or fitted
	within a most width and height.

	*	`(SVG-load stream [scale most_w most_h]) -> :nil | canvas`

*	**`CWB-info` / `CWB-load`**: A whiteboard document drawn as a picture.

	*	`(CWB-load stream [scale]) -> :nil | canvas`

## Symbol Font

The symbol font of the toolbars, `fonts/Symbols.ctf`, made by the system:
each symbol is data drawn with strokes on a grid of 24, and the `symbols`
command makes the fonts and the names of `lib/consts/symbols.inc`.

*	**`*symbols*`**: The symbols, each a name and its items, in code order
	from 0xe000; a new one goes on the end. `lib/gui/symbol_set.inc`.

*	**`*sym_themes*`**: Each font made, its file, stroke weight, join and
	cap.

*	**`s-line` / `s-loop` / `s-arc` / `s-ring` / `s-disc` / `s-box` /
	`s-rrect` / `s-fill`**: Strokes and filled shapes a symbol is drawn
	with.

	*	`(s-line x y x y ...) -> items`

	*	`(s-arc cx cy r a0 a1 [steps]) -> items`

*	**`s-arrow` / `s-arc-arrow` / `s-head` / `s-corners`**: Arrows, heads and
	corner marks.

	*	`(s-arrow x y x1 y1 [h]) -> items`

*	**`s-map` / `s-mirror` / `s-flip` / `s-turn` / `s-small` / `s-deg`**:
	Items moved, mirrored, flipped, turned and made small.

	*	`(s-map items fx fy [fr]) -> items`

*	**`s-all` / `s-global`**: The badges, three dots for all of them and a
	ring for everywhere.

*	**`sym-font` / `sym-glyph` / `sym-paths` / `sym-wind`**: A whole `.ctf`
	made from the symbols, a glyph, the stroked outlines of a symbol, and
	those outlines wound one way.

	*	`(sym-font symbols radius joint cap) -> str`

	*	`(sym-paths items radius joint cap) -> paths`

*	**`sym-names-text` / `sym-code-hex`**: The text of
	`lib/consts/symbols.inc`, and a code as four hex digits.

Detail: `docs/ai_digest/symbol_font.md`.

## Desktop Themes

`lib/gui/theme.inc`. A theme is the look of every view: its papers, inks and fonts,
how wide its edges are, how round its corners, and the greys its widgets are drawn in. Each is a
file, `lib/gui/themes/<name>.tre`, Slate and Classic, and a new one is there to be
chosen by being there. It has every name the others have,
`tests/lib/gui/theme.lisp` holds it to that. Which of the four symbol fonts is
beside it, so any theme may have any symbols. What a user chose, in the Themes
app, is in `usr/<user>/theme.tre`; one who has not has Slate and Light. It is one
str as it is passed about, `"Slate,Light"`.

What a user's own `env.inc` says otherwise is laid over the theme and is left by a
change of it. A change is seen at once: the GUI sends every window `+event_theme`,
and `(. window :event)` finds its look again, lays it out and draws. An app does
nothing for it but pass on the events it does not know. What it gave a view by
the name of a variant, `:font :font_small`, follows the theme; a value of its
own, `+argb_white`, stays.

*	**`theme-looks`**: The names of the themes there are.

	*	`(theme-looks) -> (look ...)`

*	**`theme-props`**: The names of a theme and their values, its fonts made.

	*	`(theme-props look symbols_file) -> ((key val) ...)`

*	**`theme-named` / `theme-parts`**: The two of a choice as one str, and
	that as the two.

	*	`(theme-named look symbols) -> name`

	*	`(theme-parts name) -> (look symbols)`

*	**`theme-file`**: The font of a name of symbols.

	*	`(theme-file symbols) -> file`

*	**`theme-current` / `theme-save`**: The choice a user has, and setting
	it.

	*	`(theme-current home) -> name`

	*	`(theme-save home name)`

*	**`:ctx_skin`**: A box drawn as the theme has it, any size, in a colour: the
	nine sections of a sheet, `lib/gui/skin.inc`, made the once in white and greys
	for its greys, border, radius and place in a group, and kept for all the
	apps of a node. `style` is the property with its greys, `:border_skin_raised`, or `:flat`.
	With `plain` its face is just that colour.

	*	`(. view :ctx_skin style border radius col x y width height [location shadow dark plain]) -> view`

*	**`:ctx_blit`** takes the size of the part of the texture last, and stretches it to the place
	if it is another.

	*	`(. view :ctx_blit tid col x y w h [sx sy [sw sh]]) -> view`

*	**`desktop-size` / `desktop-keep`**: `lib/gui/desktop.inc`, the size the host
	window was left at, or that it had the whole screen, kept in
	`usr/<user>/desktop.tre`, and what a desktop is opened at.

	*	`(desktop-size home width height) -> (width height full)`

	*	`(desktop-keep home size)`

Detail: `docs/gui/widgets.md`, `docs/ai_digest/symbol_font.md`.

## UI Declarative Tree Builders

Macros for assembling declarative widget hierarchies.

*	**`ui-root` / `ui-element`**: Base macros for defining component trees.

	*	`(ui-root name constructor [props] [body ...]) -> view`

	*	`(ui-element name constructor [props] [body ...]) -> view`

*	**`ui-props`**: For a macro of an app's own that makes a widget: the
	props it was given, a list held in a variable, with these before them,
	the ones a caller gives being the ones that count.

	*	`(ui-props props [prop val ...]) -> props`

*	**The widget classes**: `View`, the base of them all, `Window`,
	`Backdrop`, `Flow`, `Grid`, `Stack`, `Scroll`, `Sheet`, `Items`, `Text`,
	`Label`, `Title`, `Button`, `Node`, a text that is pressed, `Textfield`,
	`Slider`, `Spinner`, `Radiobar`, `Progress`, `Hchart`, `Stroke`, `Mask`,
	`Vdu`, `Edit`, a text to edit, `Md`, `Files` and `Canvas`, each of
	`gui/<name>/lisp.inc`, what the macros below make and an app makes by
	hand, `(. parent :add_child child)`. `xxx?` asks if a view is one.

	*	`(View) -> view`, and so all but those below

	*	`(Stack tabs) -> stack`

	*	`(Scroll flags) -> scroll`

	*	`(Radiobar symbols [mode]) -> radiobar`, with mode each button on or
		off by itself

	*	`(Hchart title num_marks) -> hchart`

	*	`(Md [text_lines]) -> md`

	*	`(Files title event) -> files`

*	**`ui-view`**: A plain view, to draw in or to hold others.

	*	`(ui-view name [props] [body ...]) -> view`

*	**`ui-window`**: Window container with shadow and drag borders.

	*	`(ui-window name [props] [body ...]) -> window`

*	**`ui-flow` / `ui-grid` / `ui-stack`**: Layout containers.

	*	`(ui-flow name [props] [body ...]) -> flow`

	*	`(ui-grid name [props] [body ...]) -> grid`

	*	`(ui-stack name tabs [props] [body ...]) -> stack`

*	**`ui-button` / `ui-buttons` / `ui-title-bar`**: Button controls.

	*	`(ui-button name [props] [body ...]) -> button`

	*	`(ui-buttons symbols event [props])`

	*	`(ui-title-bar name title symbols event [props]) -> flow`

*	**`ui-text` / `ui-label` / `ui-title` / `ui-md`**: Text rendering widgets.

	*	`(ui-text name [props]) -> text`

	*	`(ui-label name [props] [body ...]) -> label`

	*	`(ui-status name [props] [body ...]) -> status`, a label never as wide
		as its words, only as its `:min_width` or the room it is given

	*	`(ui-title name [props]) -> title`

	*	`(ui-md name [text_lines] [props] [body ...]) -> md`

*	**`ui-textfield` / `ui-slider` / `ui-scroll` / `ui-spinner`**:
	Interactive controls.

	*	`(ui-textfield name [props]) -> textfield`

	*	`(ui-slider name [props]) -> slider`

	*	`(ui-scroll name flags [props] [body ...]) -> scroll`

	*	`(ui-spinner name [props]) -> spinner`

*	**`ui-items` / `ui-sheet`**: A list of items of which only those seen are
	views, made as they are by `:item_fn`, put in a `ui-scroll`; and a scroll
	up and down that makes what it holds fit its width each time it is laid
	out.

	*	`(ui-items name [props]) -> items`

	*	`(ui-sheet name [props] [body ...]) -> sheet`

*	**`ui-hchart`**: A chart of bars across, with a scale of so many marks.

	*	`(ui-hchart name title num_marks [props]) -> hchart`

*	**`ui-radio-bar` / `ui-toggle-bar` / `ui-tool-bar`**: Bar containers.

	*	`(ui-radio-bar name symbols [props]) -> radiobar`

	*	`(ui-toggle-bar name symbols [props]) -> radiobar`

	*	`(ui-tool-bar name [props] [body ...]) -> flow`

*	**`ui-canvas` / `ui-vdu` / `ui-backdrop` / `ui-stroke` /
	`ui-progress`**: Specialized display widgets.

	*	`(ui-canvas name width height scale [props]) -> canvas`

	*	`(ui-vdu name [props]) -> vdu`

	*	`(ui-backdrop name [props] [body ...]) -> backdrop`

	*	`(ui-stroke name [props]) -> stroke`

	*	`(ui-progress name [props]) -> progress`

*	**`ui-files`**: Hierarchical filesystem tree browser widget.

	*	`(ui-files name title event [props]) -> files`

*	**`ui-tool-tips`**: Attaches tooltip strings to children of a container.

	*	`(ui-tool-tips view tips)`

*	**`view-variant` / `view-resolve`**: A property of a view made by hand
	given the user's variant of it, `(view-variant label :font :font_small)`,
	as a `ui-` form gives it, and kept, so a new theme or user finds it
	again; and every view of a tree given the values its variants have where
	it is.

	*	`(view-variant view key variant) -> view`

	*	`(view-resolve view) -> view`

*	**`env-props` / `env-theme`**: The properties of views in the user's
	`*env*`, those the screen has, and the look of a theme put in
	place of what is there, the symbol fonts that changed given back.

	*	`(env-props) -> ((key val) ...)`

	*	`(env-theme name) -> ((old new) ...)`

*	**`ui-find` / `ui-save`**: The first of a view and those in it whose key
	is a value, a `:type` by its name; and the tree of them written to a
	stream, each its type, its bounds and its properties, `depth` levels of
	children and only `keys` if given.

	*	`(ui-find view key value) -> :nil | view`

	*	`(ui-save stream view [depth keys]) -> tree | :nil`

*	**`page-scale` / `md-scale`**: A size by the zoom of the app's
	`*window*`, or by a zoom.

	*	`(page-scale size) -> size`

	*	`(md-scale size zoom) -> size`

*	**`md-link-file` / `md-anchor`**: The file a link of a Markdown document
	goes to, from the folder of the document, and the name a heading is found
	by, `file.md#name`.

	*	`(md-link-file file target) -> path`

	*	`(md-anchor text) -> name`

Detail: `docs/ai_digest/gui_views.md`, `docs/ai_digest/gui_composition.md`.

## Vector Paths and 2D Geometry

2D vector shape generation, stroke tessellation, and intersection testing.

*	**`path-gen-arc`**: Generates arc path coordinates.

	*	`(path-gen-arc cx cy start end radius dst) -> dst`

*	**`path-gen-cubic` / `path-gen-quadratic`**: Generates Bézier curves.

	*	`(path-gen-cubic p1x p1y p2x p2y p3x p3y p4x p4y dst) -> dst`

	*	`(path-gen-quadratic p1x p1y p2x p2y p3x p3y dst) -> dst`

*	**`path-gen-rect` / `path-gen-ellipse`**: Generates geometric primitives.

	*	`(path-gen-rect x y x1 y1 rx ry dst) -> dst`

	*	`(path-gen-ellipse cx cy rx ry dst) -> dst`

*	**`path-gen-earc`**: The arc of an ellipse from one point to another, as
	the A of an SVG path has it, `phi` the turn of the ellipse in radians,
	`large` and `sweep` 0 or not. The first point is taken to be in `dst`.

	*	`(path-gen-earc x1 y1 rx ry phi large sweep x2 y2 dst) -> dst`

*	**`path-gen-paths`**: Parses an SVG path data string into open/closed paths.

	*	`(path-gen-paths svg_d) -> ((:nil|:t path) ...)`

*	**`path-filter` / `path-simplify` / `path-smooth`**: Geometric path optimization.

	*	`(path-filter tol src dst) -> dst`

	*	`(path-simplify tol src dst) -> dst`

	*	`(path-smooth src) -> dst`

*	**`path-stroke-polygon` / `path-stroke-polyline`**: Generates expanded
	polygon strokes from paths.

	*	`(path-stroke-polygon path radius join) -> paths`

	*	`(path-stroke-polyline path radius join cap1 cap2) -> path`

*	**`path-stroke-polygons` / `path-stroke-polylines`**: Batch stroke operations.

	*	`(path-stroke-polygons dst radius join src) -> dst`

	*	`(path-stroke-polylines dst radius join cap1 cap2 src) -> dst`

*	**`path-dashes` / `path-dash`**: A line as dashes, each a path of its own
	to stroke: of a pattern, `(dash gap dash gap ...)`, begun so far into it,
	or of one dash and gap. Closed, it goes round back to its start.

	*	`(path-dashes src pattern offset [closed]) -> (path ...)`

	*	`(path-dash src dash gap [closed]) -> (path ...)`

*	**`path-glow`**: The halos round a shape, its closed paths stroked round
	each radius, a set of polygons for each. Fill them by the none zero rule,
	the widest first, in a colour that is seen through.

	*	`(path-glow paths radii join) -> (paths ...)`

*	**`path-angle`**: The angle of a vector of fixeds, in radians, from the x
	axis round toward the y axis, more than -pi and no more than pi.

	*	`(path-angle x y) -> angle`

*	**`mat3x2-mul`**: Multiplies two 3x2 fixed point matrices, the one on
	the right first; the output may be either input.

	*	`(mat3x2-mul ma mb [out]) -> out`

*	**`mat3x2-vec2-mul`**: Multiplies path vertices by a 3x2 transformation
	matrix.

	*	`(mat3x2-vec2-mul m3x2 src dst) -> dst`

*	**`path-svg`**: Tokenizes SVG path commands and coordinate tokens.

	*	`(path-svg d) -> commands`

*	**`vec-bounds-2d` / `vec-bounds-box` / `vec-bounds-ball` /
	`vec-bounds-sphere`**: Bounding volume calculations. The box of
	vertices a stride apart in a doubles, its least corner and its most;
	a ball of them: the middle of their box out to the furthest, or
	Ritter's, each in VP below. The bake's ball, `lib/physics/bake.inc`,
	and the scene's.

	*	`(vec-bounds-2d paths) -> (min_v2 max_v2)`

	*	`(vec-bounds-box verts [stride]) -> (lo hi)`

	*	`(vec-bounds-ball verts [stride]) -> (centre radius)`

	*	`(vec-bounds-sphere verts [stride]) -> (center_v3 radius)`

*	**`vec-box-of` / `vec-box-round`**: The box a list of places are in, and
	the box round a list of boxes.

	*	`(vec-box-of places) -> (lo hi)`

	*	`(vec-box-round boxes) -> (lo hi)`

*	**`vec-clamp` / `vec-dist-to-box`**: What of a box is nearest a place,
	that place if it is in it, and how far off that is, 0 in it. A ball meets
	a box if that is less than its radius. The second is in VP.

	*	`(vec-clamp p lo hi [out]) -> vec`

	*	`(vec-dist-to-box p lo hi) -> length`

*	**`vec-nearest-on-line` / `vec-dist-to-line` / `vec-sdist-to-line`**: What
	of a line between two places is nearest a place, how far off that is, and
	the square of it.

	*	`(vec-nearest-on-line p p1 p2) -> doubles`

	*	`(vec-dist-to-line p p1 p2) -> length`

	*	`(vec-sdist-to-line p p1 p2) -> length squared`

*	**`doubles-of` / `vec3-of`**: Numbers as they are written, of any kind, as
	doubles: a list of them, or three.

	*	`(doubles-of vals) -> doubles`

	*	`(vec3-of x y z) -> doubles`

*	**`vec-moments` / `vec-extents` / `vec-far` / `vec-ritter`**: Points a
	stride apart in a doubles, their x y z the first three of each, in VP,
	`lib/math/lisp.vp`: their mean and the moments of their spread, the 3x3
	whose axes they spread along most; their least and most along three
	axes, the dot of each with each; the square of the furthest from a
	place; and Ritter's ball. The bake of a mesh is made of them.

	*	`(vec-moments points stride out) -> out`, 12: the mean, the nine

	*	`(vec-extents points stride axes out) -> out`, 6: least, most

	*	`(vec-far points stride at) -> double`

	*	`(vec-ritter points stride out) -> out`, 4: middle, radius

*	**`vec-point-in-polygon`**: Tests if a 2D point is enclosed by a polygon.

	*	`(vec-point-in-polygon p paths winding_mode) -> :t | :nil`

*	**`vec-perp-2d` / `vec-det`**: Vector products of the plane.

	*	`(vec-perp-2d (x y)) -> list`

	*	`(vec-det (x1 y1) (x2 y2)) -> num`

*	**`vec-intersect-2d` / `vec-intersect-lines-2d`**: 2D line
	intersection solvers.

	*	`(vec-intersect-2d l1_p1 av l2_p1 bv) -> (ix iy)`

	*	`(vec-intersect-lines-2d l1_p1 l1_p2 l2_p1 l2_p2) -> (ix iy)`

*	**`vec-collide-lines-2d` / `vec-collide-thick-lines-2d`**: Collision
	detection tests.

	*	`(vec-collide-lines-2d l1_p1 l1_p2 l2_p1 l2_p2) -> :t | :nil`

	*	`(vec-collide-thick-lines-2d l1_p1 l1_p2 l2_p1 l2_p2 r) -> :t | :nil`

*	**`vec-length` / `vec-dist` / `vec-sdist`**: The length of a vector, how
	far apart two are, and the square of that, a number of the kind they hold.

	*	`(vec-length p) -> num`

	*	`(vec-dist p1 p2) -> num`

	*	`(vec-sdist p1 p2) -> num`

*	**`ray-span` / `ray-box` / `ray-ball`**: How far along a way a line from a
	place goes into a box and comes out, 0 if it starts in it; where it goes
	in, if that is no further than `most`; and where it first meets a ball, the
	way one of length 1, none from in the ball. The last two are in VP. Of many
	boxes ask a nest, `(nest-met)`, and of the bodies of a physics world its
	`:cast` and `:within`, that take a ball too.

	*	`(ray-span from way lo hi) -> :nil | (in out)`

	*	`(ray-box from way lo hi most) -> :nil | along`

	*	`(ray-ball from way mid r most) -> :nil | along`

*	**Closed curves**, `lib/math/curve.inc`: a curve is two doubles, its xs
	and zs, a closed line of samples round a loop.

	*	`(curve-controls shape lobes n radius spread skew picks wander wide
		swell) -> ((x z) ...)`: control points round a `:loop`, a `:knot` (a
		Lissajous figure of so many lobes, one crossing fewer) or a `:ring`
		(twice round, crossing itself lobes times), each wandered by two picks
		from 0 to 1, `(iso-picks)`.

	*	`(curve-through keys sub) -> (doubles ...)`: an open curve through
		keys of any many numbers each, sub steps from one to the next.

	*	`(curve-dense controls fine fine_most) -> (xs zs)`: the closed
		centripetal Catmull-Rom spline through them, no loops or cusps.

	*	`(curve-resample xs zs step_most) -> (xs zs step)` along the
		straights, `(curve-resample-spline xs zs step_most)` along the
		Catmull-Rom curve through the samples: a whole number round, each
		step apart, a little over step_most.

	*	`(curve-turn xs zs i) -> double`: how sharp it turns at sample i, 1
		over the radius, plus to the left; `(curve-ways xs zs step smooth) ->
		(txs tzs ks)`, its way along and its sharpness smoothed;
		`(curve-smooth? xs zs kink)`, no step turning more than a cos from the
		one before.

	*	`(curve-round xs zs step step_most least span look passes) -> (xs zs
		step)`: none turning tighter than least round, the stretch round
		each that does eased, its turn spread along it, then resampled along
		its spline; a curve with none as it was.

	*	`(curve-grid xs zs cell)`, `(curve-near grid cell x z)`, `(curve-crosses
		xs zs grid cell far) -> ((i j) ...)` where it crosses itself, `(curve-clear?
		xs zs grid cell gap far crosses near)` whether parts far apart along it
		keep gap apart, `(curve-sine txs tzs i j)`, `(curve-apart i j n)`.

	*	`(curve-mix vs at) -> double`: a closed curve's value so far round, `at`
		a number of its samples, any real, on the Catmull-Rom curve through
		them; `(curve-mixes curves at out) -> out`, of a list of them at the
		one place; `(curve-angle xs zs at) -> double`, `(atan2 z x)` of two;
		and `(curve-hermite a0 m0 a1 m1 len d) -> (at way)`, a cubic from `a0`
		going `m0` to `a1` going `m1`, `d` along its `len`. Natives.

*	**Profiles**, `lib/math/profile.inc`: the heights of a closed curve.

	*	`(profile-make n step high grade crosses clears picks shape) ->
		doubles`: waves round it, as high as high, no steeper than grade and no
		sharper than a radius, then the parts over and under each crossing
		bumped apart by just its clear, all found at once; shape is `(waves
		shortest radius crest less tries room share slope)`.

	*	`(profile-steepest hs step)`, `(profile-sharpest hs step)`,
		`(profile-box hs w)` the running mean, `(profile-solve rows wants)` a
		few equations by elimination.

	*	`(profile-bumped hs step slope grade share crosses clears) -> doubles`:
		heights bumped apart at each crossing, `(curve-crosses)`, by its clear.

*	**Triangulate**, `lib/math/triangulate.inc`: a polygon with holes cut
	into triangles of its own points, holes bridged into their outer as
	Eberly has it, then ears. `docs/lisp/triangulate.md`.

	*	`(tri-rings xs ys rings) -> nums`: rings of point indices, outers
		counter clockwise, holes clockwise, cut to triangles, three
		indices each, counter clockwise.

	*	`(tri-area xs ys ring) -> double`: twice a ring's area, over 0
		counter clockwise.

	*	`(tri-turn xs ys a b c) -> double`: twice a triangle's area.

*	**Binary space partitions**, `lib/math/bsp.inc`: a tree of lines on a
	plane, `(lines kids root)`, each node's line a point and a way, its
	front its right, down to the leaves, each a convex cell. A level of a
	game of the WAD kind is one, its nodes as they are. `docs/lisp/bsp.md`.

	*	`(bsp-leaf bsp x y) -> leaf`: the leaf a point is in.

	*	`(bsp-order bsp x y) -> nums`: every leaf, in the order a point
		sees them, none behind one after it; not by how far.

	*	`(bsp-cells bsp box) -> (doubles ...)`: each leaf's cell, the box cut
		by the lines down to it; `(bsp-cut poly x y dx dy)`, a convex
		polygon cut by a line, its front kept; `(bsp-front? lines node x
		y)`, `(bsp-leaf-kid leaf)`, `(bsp-kid-leaf kid)`.

## Number Constants

The doubles and floats a name says better than their digits, in
`lib/consts/numbers.inc`. Any other is written as it is, `1d` `0.5d` `2f`.

*	**`+double_pi` / `+double_hpi` / `+double_2pi`**: Pi, half and twice it,
	as near as each kind holds it, and `+float_pi` and the rest.

*	**`+double_1/3` / `+double_-1/3`**: A third, and its negative.

*	**`+double_second`**: `+second` as a double, to make a time in microseconds
	one in seconds.

## 3D Mathematics, Meshes, and Isosurfaces

3D matrices, camera frustums, marching-cubes isosurfaces, and scene graphs.

*	**`mat4x4-unity` / `mat4x4-rotx` / `mat4x4-roty` / `mat4x4-rotz`**: 4x4
	rotation constructors.

	*	`(mat4x4-unity) -> doubles`

	*	`(mat4x4-rotx a) -> doubles`

	*	`(mat4x4-roty a) -> doubles`

	*	`(mat4x4-rotz a) -> doubles`

*	**`mat4x4-translate` / `mat4x4-scale` / `mat4x4-frustum`**: 4x4 transformation
	and perspective frustum constructors.

	*	`(mat4x4-translate x y z) -> doubles`

	*	`(mat4x4-scale x y z) -> doubles`

	*	`(mat4x4-frustum left right top bottom near far) -> doubles`

	*	`(mat4x4-axes x y z at) -> matrix`, a thing by its three ways of
		the world and a place.

*	**`Mesh` / `Mesh-sphere` / `Mesh-cylinder` / `Mesh-torus` / `Mesh-iso` /
	`Mesh-obj` / `Mesh-data`**: 3D triangle mesh representations.

*	**`Scene` / `Scene-node` / `Scene-object`**: Hierarchical 3D scene graph.

*	**`:normals` / `:optimise`**: Of a `Mesh`, a normal made for each of its
	triangles, and its vertices and normals that are the same made one.

	*	`(. mesh :normals) -> mesh`, `(. mesh :optimise) -> mesh`

*	**`iso-surface`**: Calculates marching-cubes triangle facets from an 8-corner
	voxel grid cell.

	*	`(iso-surface grid isolevel) -> tris`

*	**`Iso` / `Iso-sphere` / `Iso-cube` / `Iso-tetra` / `Iso-capsule`**: Volumetric
	implicit field definitions, `lib/mesh/surface.inc`.

*	**`Iso-field`**: The base of a shape's field: size cubed samples, each at its
	place in the cube -1 to 1, the shape a method `(:field x y z)`, a near
	distance to its surface, less than 0 inside, made a mesh by `(Mesh-iso iso
	0d)`. The demos' shapes are fields written as shaders instead,
	`lib/mesh/field.inc` below, run on the GPU or as native code.

	*	`(iso-smooth-min a b k)`: the least of two distances blended over `k`,
		so parts run together; `(iso-len3 a b c)`,
		`(iso-segment x y z ax ay az bx by bz)`, how far a place is from a line.

	*	`(iso-picks seed n)`, n numbers from 0 to 1 of a seed, the same on every
		node, `(rnd-picks)` of `lib/math/random.inc`; `(iso-way a b [r])`, a
		way out of two of them, of length 1 or r.

*	**Solids along a line**, `lib/mesh/`: a kit whose every solid is
	closed and wound right.

	*	`path.inc`: `(path-make xs zs hs txs tzs banks step half) -> spine`, a
		road's frames; `(path-frames origins acrosses unders ways ups banks
		half alongs [loop])`, any line's; `(path-at spine i d drop) -> (p up)`
		d across and drop under, banked, `(path-level spine i d rise)`,
		`(path-way spine i)`, `(path-out spine i side)`, `(path-along spine i
		t)`, `(path-lift spine i d)`, `(path-index spine i)`.

	*	`solid.inc`: `(solid-make [bare])`, `(solid-face s a b c d n0 n1 attrs_a
		attrs_b attrs_c attrs_d [out])` two triangles turned as out says,
		`(solid-prism s corners lo hi attrs)`, `(solid-verts s)`, `(solid-box
		s)`, `(solid-hull s put rings attrs [edge])`, a hull of rings of eight,
		its corners cut, its bevels drawn with `edge`, `(solid-skin s rings
		attrs_of front back)`, a smooth one, and `(solid-oval many put along
		wide low high top bottom [side])` a rounded ring for it, a car's
		body, `(solid-turned s sides axis at profile attrs [soft])`, what is
		turned on a lathe, a drum, a bearing, a dome, and `(solid-loft s rings
		attrs [edge])`, a solid skinned over rings of as many places each, a
		hull, a limb, flat faced, its ends filled.

	*	`sweep.inc`: `(sweep-along s spine i0 i1 section attrs [open t0 t1])`,
		`(section i) -> ((d drop kind [from to]) ...)` counter clockwise
		looking back along, `(attrs along d kind) -> doubles`; `t0` and
		`t1` begin and end it between samples; its caps as its sections lie.

	*	`member.inc`: the straight pieces a structure is made of, swept
		from one place to another, capped, faced with panels laid in metres,
		`(attrs along d kind)` along its length and round its section:
		`(member-box s from to wide deep up kind attrs)`, a box section,
		and `(member-tube s from to radius sides up kind attrs)`. Bridges,
		braces, legs and Trench's spokes. For a member of a section of your
		own, `(member-spine from to up) -> spine`, the path of its two ends,
		and `(member-round pts kind) -> ((d drop kind from to) ...)`, a
		section of points `(d drop)`, for `(sweep-along)`.

	*	`track.inc`: a track round its wheels, all in one plane, z along and y
		up: `(track-path ((z y) ...) out) -> way`, the way round wheels out
		from their middles, doubles; `(track-at way s) -> (z y az ay)`, the
		place so far along it and the way it goes there; and `(track-links way
		many gone) -> ((z y az ay) ...)`, the middles of so many links once
		they have gone so far.

	*	`check.inc`: `(mesh-edges verts stride) -> (open doubled)`,
		`(mesh-misturned verts stride) -> count`; and the land scanner's,
		each of a fault a tool must not make: `(mesh-slope verts t
		stride)`, `(mesh-steep verts stride slope)` the triangles steeper
		than a land's slopes but not walls, `(mesh-folds verts stride
		turn)` two triangles over a knife edge's crest, `(mesh-hairs verts
		stride near) -> (pairs slivers)` vertices a hair apart and slivers,
		`(mesh-overshoot verts stride x0 z0 cell tol)` a point between a
		grid's places above or below its cell's corners, a horn or a pit.
		And `(mesh-fights verts stride kind) -> num`, pairs of triangles of
		two kinds, the number at `kind` of a vertex, that lie in one plane,
		one on the other, and flicker.

*	**Land**, `lib/mesh/land.inc`: one height a place, made a mesh a chunk
	at a time.

	*	`(land-slabs x0 z0 cell v xs zs txs tzs ks step spread inside reach_at
		start visit)`: each sample of a line whose slab reaches the grid,
		`(start i) -> ctx`, then `(visit ctx i q a d ad dx dz)` each place.

	*	`(land-spread vals w cell slope up)`: seeds of a grid spread: each
		place the lowest of every seed's value and slope a metre the way from
		it, or with up the highest less it, a cutting's ceiling and a bank's
		floor, nowhere steeper than slope. Its passes are the native
		`(land-spread-grid vals base from w rise up)`, `lib/mesh/lisp.vp`.
		`(land-crop a w m v)` a grid made m places bigger each way, cut back.

	*	`(land-fit hs los his hlo hhi floors soft share)`: soft bounds, a
		cutting's top eased over a shoulder, then hard;
		`+land_no_lo` `+land_no_hi` none.

	*	`(land-normals hs v cell)`, `(land-mesh fine rim coarse x0 z0 cell
		cells extras floors faces face_near side_reach eps skirt flat) ->
		(verts lo hi)`: the mesh, morphing to the level up, skirts, cut at
		faces, each `(x z wx wz near edges)`, its plain cells reduced to
		within flat; rim the grid's heights a place more all round. Every
		height of it is of the one grid: where a cut crosses a cell's side
		each side's point is that side's height along the cut, between its
		places next to the cut, or behind it the height of what stands
		along the cut there, `edges` each side `((across height) ...)`,
		`(land-edge edges across)`, so the land meets a wall's top; a place
		within `+land_weld` of the cut on it; the one point if less than
		that apart, past all that stands along the face, or where the cut
		ends; an end of a mouth within it of an end of the cut that end; no
		triangle with a corner twice is made. `docs/lisp/mesh.md`.

*	**Reduce**, `lib/mesh/reduce.inc`: `(mesh-reduce verts tris locked tol
	plan held) -> tris`, a height field's triangles fewer. tris each (a b
	c) of verts, going round the one way seen over the plane, plan the two
	indices of a vertex's place in it, held those that stay within tol of
	every place taken out, as first made; locked vertices stay. Its fit of
	a hole and its cut by ears are natives, `(reduce-fits)` and
	`(reduce-ears)`, `lib/mesh/lisp.vp`.

*	**A rock**, `lib/mesh/rock.inc`, `(rock-corners size seed squash cuts
	bites [mid chips]) -> floats`: a ball squashed along its axes, lumped and
	ridged by the shaders' own noise, cut by planes, bitten by balls and
	chipped, a field of `lib/mesh/field.inc`, `lib/mesh/rock.shader`, its
	corners as the shaders want them; `(rock-form ...)` its inputs and
	buffers. Space's rocks, Trench's and Water's boulders. Its field is how
	far the rock goes along each way out from its middle, so every way out
	leaves it the once and it is the one closed piece of any numbers, no
	lump or flake apart; then its biggest island kept, `(mesh-mainland)`,
	for a speck finer than its grid.

*	**A field as a shader**, `lib/mesh/field.inc`: a shape's field written in
	the shader language, `(defun field :float (:vec3 p) ...)`, run as a
	kernel over its whole grid, on the GPU of the node, or on a machine with
	none on the CPU, never some of each, `(shader-run)`, and marched, in VP,
	`(field-march-cubes)` of `lib/mesh/lisp.vp`. `docs/lisp/mesh.md`.

	*	`(field-load file) -> field`.

	*	`(field-corners field size [vals bufs flat]) -> floats`, the mesh
		of a shape in the cube -1 to 1, its corners x y z 1 and the
		normal, the field's slope, or flat.

	*	`(field-grid field x y z stride step side [vals bufs]) -> floats`
		and `(field-march grid side x y z stride step [flat]) -> floats`,
		for a world of chunks: a place two grids share has the one value
		in both.

	*	`(mesh-islands corners [stride]) -> (floats ...)`, a mesh's
		islands, the triangles that share corners, a corner the one place
		by its bits as the march makes it; and `(mesh-mainland corners
		[stride]) -> floats`, its biggest, every other dropped. A field is
		written so its shape is the one piece, how far it goes along each
		way out from its middle, the rock's and the sandstone's; the
		mainland only takes off a speck the grid makes of it.

*	**Morph**, `lib/mesh/morph.inc`: levels of detail of one thing, each
	corner of a finer mesh given the nearest place to it of a coarser one
	and the normal there, for a vertex shader to bring the one to the
	other's shape as it goes further off, so none pops where they change
	places. A mesh is its corners, seven floats each, x y z w and the
	normal, three a triangle. Drive's trees and cars, Space's rocks,
	Water's stones and weed. `docs/lisp/mesh.md`.

	*	`(mesh-morph fine coarse [stride normal_at]) -> floats`, each
		corner of fine then its place and normal on coarse, thirteen
		floats; coarse `:nil`, the coarsest, its own. Of an app's own
		layout with `stride` and where its normal is, `normal_at`.

	*	`(mesh-grid corners) -> (starts order place dims)`, the triangles
		in a grid of cells by their middles, for `(mesh-nearest)`.

	*	`(mesh-nearest verts stride at corners starts order place dims) ->
		verts`, native, `lib/mesh/lisp.vp`: for each vertex of verts, its x
		y z first, the nearest place of the surface and its normal written
		at `at`, looked for in rings of cells round its own, Ericson's
		closest point of a triangle.

*	**`obj-read` / `mtl-read` / `obj-flat` / `obj-fit` / `obj-fours`**:
	Wavefront OBJ models and their materials read, a group's triangles
	flattened to corners of eight numbers, place, picture's place and normal,
	the matrix that puts a model in a ball of radius 1 about 0, and its
	places each x y z 1, `lib/mesh/obj.inc`.

	*	`(obj-read stream) -> emap`

	*	`(obj-flat obj corners [matrix]) -> doubles`

	*	`(obj-fit obj [fours]) -> mat4x4`, `(obj-fours obj) -> doubles`

*	**`sweep-section` / `sweep-at` / `sweep-cap` / `sweep-area` /
	`sweep-ears` / `sweep-turn` / `sweep-inside?`, `solid-box` / `solid-put`
	/ `solid-outward?`, `path-n`, `mesh-place` /
	`mesh-open-inside` / `mesh-turn` / `mesh-flat?`**: The kit's parts below
	its sweeps, solids, paths and checks: a section's points, an end capped,
	a section's ears, a solid's box and vertices, and the measures of one
	triangle. A solid's vertex is a `+solid_vert`, its place `at`, 1 and
	its `normal`, its attrs from `+solid_vert_size`: an app's own go on
	from there, `(enums +station_vert +solid_vert_size (enum along d
	kind))`, Fleet.

## Turns, Views and Plane Matrices

The parts of `lib/math/` the sections above lack: quaternions, frames, view
culling, a running mean, 3x2 and 3x4 matrices, and more vector helpers. The
inverse turns, `(atan)` `(asin)` `(acos)` `(atan2)`, are every task's, with no
import, and are told in `lisp_primitives.md`.

*	**`quat-unity` / `quat-axis-angle` / `quat-between` / `quat-frame`**:
	Quaternions, doubles w x y z, `lib/math/quaternion.inc`, made.

	*	`(quat-axis-angle axis angle) -> doubles`

	*	`(quat-between a b) -> doubles`

	*	`(quat-frame forward up) -> doubles`

*	**`quat-mul` / `quat-vec3-rot`**: The product of two turns, and vec3s
	turned, natives.

	*	`(quat-mul qa qb [out]) -> doubles`

	*	`(quat-vec3-rot q v [out]) -> doubles`

*	**`quat-place`**: Instances in a floats, as a GPU has them, each turned
	and moved in place, a native.

	*	`(quat-place insts stride p q) -> insts`

*	**`quat-slerp` / `quat-toward` / `quat-angle`**: From one turn to another
	along the shortest arc.

	*	`(quat-slerp a b t) -> doubles`

	*	`(quat-toward q b most) -> doubles`

*	**`quat-conj` / `quat-unit` / `quat-mat4x4` / `quat-model` /
	`quat-axes` / `quat-axes-turn`**: The turn back, made of length 1, its
	matrix, the model matrix of a thing so turned, so big, at a place, its
	axes, and the turn of three axes.

	*	`(quat-model q size x y z) -> doubles`

*	**`frame-in` / `frame-ray` / `frame-out` / `frame-on` / `frame-back` /
	`frame-model`**: A
	frame, `(at turn)`, where a thing made in a frame of its own is and how it
	is turned in another, `lib/math/frame.inc`: a place taken into it and out,
	one that is on another, the one it is in as seen from it, and its matrix.

	*	`(frame-in p frame) -> doubles`

	*	`(frame-ray from way frame) -> (from way)`, a line in it, to be tried
		on what is square to it, `(ray-box)`

	*	`(frame-out p frame) -> doubles`

	*	`(frame-on frame on) -> frame`

	*	`(frame-back frame) -> frame`

	*	`(frame-model frame) -> mat4`

*	**`angle-near` / `angle-round`**: An angle as the same one from -pi to pi,
	the shorter way of a turn, and from 0 up to 2 pi, `lib/math/scalar.inc`.

	*	`(angle-near a) -> double`

	*	`(angle-round a) -> double`

*	**`ease-unit` / `spring-step`**: 0 to 1, slow at both ends, `lib/math/scalar.inc`;
	and a double moved toward another by a damped spring, a step of time.

	*	`(ease-unit k) -> double`

	*	`(spring-step x v to dt k [zeta]) -> (x v)`

*	**`num-wrap`**: An index brought round into 0 to `n` less 1, one less than
	0 too, `lib/math/vector.inc`; a macro that reads `n` more than once.

	*	`(num-wrap k n) -> num`

*	**`Mean`**: The mean of the last `most` of the whole numbers it is given,
	`lib/math/mean.inc`.

	*	`(Mean most) -> mean`

	*	`(. mean :next val) -> num`

*	**`view-sides` / `view-box?` / `view-ball?` / `view-way?`**: The four sides
	of an eye's frame, and whether a box or a ball is in view, the ball at a
	place or the way to it from the eye, `lib/math/view.inc`.

	*	`(view-sides forward right up spread_x spread_y) -> (side side side
		side)`

	*	`(view-box? sides eye lo hi) -> :t | :nil`

	*	`(view-ball? sides eye centre radius) -> :t | :nil`

	*	`(view-way? sides way radius) -> :t | :nil`

*	**`view-look` / `view-lens` / `view-spread` / `view-matrix`**: An eye's
	matrices: how it looks, its rows the eye's ways; its lens, a frame so
	wide and high at a distance of 1; the frame's width of the shape of a
	canvas; and the two as one, through an eye at a place.

	*	`(view-look right up forward) -> mat4x4`

	*	`(view-lens spread_x spread_y near far [reversed]) -> mat4x4`, its depth
		-1 near to 1 far, or `reversed` 1 near to 0 far, for a vertex shader
		with `(defreversed)`.

	*	`(view-spread spread_y w h) -> double`

	*	`(view-matrix lens look [eye]) -> mat4x4`

	*	`(view-middle high reach over off) -> num`, how high up a thing on the
		ground an eye is to look for as much room over it in the view as under
		it.

	*	`(view-follow look pace at vel dt ease) -> (look pace)`, a place looked
		at that goes after a thing and has it in the middle as it runs.

	*	`(view-nearest places eye way big slack) -> :nil | num`, which of some
		things the pointer is on.

	*	`(view-ray right up forward spread_x spread_y x y) -> way`, from the
		eye through a place of the frame, -1 to 1 across and up: what the
		pointer is over.

*	**`mat3x2` / `mat3x2-translate` / `mat3x2-scale` / `mat3x2-rot` /
	`mat3x2-skew` / `+mat3x2_unity`**: 3x2 matrices of the plane, fixeds.

	*	`(mat3x2 [a b tx c d ty]) -> matrix`

	*	`(mat3x2-rot angle [cx cy]) -> matrix`

*	**`mat3x2-invert` / `mat3x2-point` / `mat3x2-box`**: The inverse, a point
	moved, and the box round a moved box.

	*	`(mat3x2-box box m) -> (x y x1 y1)`

*	**`mat3x4-place` / `mat3x4-mul`**: The 3x4 matrix of a flat thing in
	space, twelve fixeds by rows. Its multiply is native, as `mat3x2-mul` is,
	`gui/path/matrix.vp`: the Rostrum's walk of a scene of figures,
	`lib/motion/rostrum.inc`.

	*	`(mat3x4-place x y z rx ry rz sx sy px py) -> matrix`

	*	`(mat3x4-mul ma mb [out]) -> out`

*	**`Vec2-q` / `Vec3-q` / `Vec4-q` / `Vec3-d` / `Vec4-d`**: Vectors of
	fixeds and doubles; `+doubles_zero3`, `+fixeds_zero2` and the like.

*	**`vec-add` / `vec-sub` / `vec-scale` / `vec-norm` / `vec-clamp` /
	`vec-reflect`**: Macros over any vector class, each with an optional
	output; also `vec-min` `vec-max` `vec-mul` `vec-div` `vec-mod` `vec-abs`.
	`vec-frac` `vec-floor` and `vec-ceil` are of fixeds only, `vec-quant` of
	doubles only.

*	**`vec-dot` / `vec-sum` / `vec-length-squared`**: The dot of two vectors,
	the sum of one and its dot with itself, a number of the kind they hold.

*	**`vec-cross-3d` / `nums-cross`**: The cross product, native, of
	any vector class, a vector of that class: of two vec3s, or of each
	vec3 of a run with that of another.

	*	`(vec-cross-3d p1 p2 [out]) -> vec3`

	*	`(nums-cross nums nums [nums]) -> nums`

*	**`nums-gather` / `nums-keep`**: Numbers of a `nums` picked out by
	another, native: a table looked up at many places at once, an error if
	one is off it; and those whose own of a mask is not 0, in order. With
	`nums-min` and the like a question asked of every cell of a board is a
	few calls, not a loop. `nums-scale` and the like refuse an empty vector,
	these two do not.

	*	`(nums-gather src at) -> nums`

	*	`(nums-keep src mask) -> nums`

*	**`vec-unit` / `vec-lerp`**: A vector made of length 1, or a copy of
	another where it has none; and the place part of the way from one
	vector to another.

	*	`(vec-unit p none) -> vec`

	*	`(vec-lerp p1 p2 t [out]) -> vec`

*	**`vec-face-normal`**: The normal of a triangle.

	*	`(vec-face-normal p0 p1 p2 none) -> vec3`

*	**`vec-manhattan-distance` / `vec-chebyshev-distance`**: Distance
	measures.

*	**`vec-box-join-2d` / `vec-collide-boxes-2d` /
	`vec-collide-line-box-2d` / `vec-nearest-on-line-2d` /
	`vec-angle-wrap`**: Boxes of the plane, lines against them, and an
	angle, a fixed only, as the same one from -pi to pi, `(angle-near)` a
	double's.

	*	`(vec-nearest-on-line-2d x y x0 y0 x1 y1) -> (px py t)`

*	**`mesh-corners` / `mesh-corners-smooth`**: A mesh as the shaders want
	it, lit flat or smooth, `lib/math/scene.inc`.

	*	`(mesh-corners mesh) -> floats`

*	**`Scene` methods**: `(. scene :render canvas size left right top bottom
	near far mode)`, `:draw` `:draws` `:mesh` `:set_shaders`; a node's
	`:set_rotation` `:set_translation` `:set_scale` `:get_matrix`; an
	object's `:get_mesh` `:set_mesh` `:get_verts` `:get_norms` `:get_tris`
	`:get_color`.

Detail: `docs/lisp/numerics.md`.

## Random Numbers of a Seed

`lib/math/random.inc`: the same numbers of the same seed on every node, so
only the seed need be sent. `(random)`, every task's, is of no seed, and the
bytes a key is made of are of `lib/crypto/random.inc`.

*	**`rnd-next` / `rnd-picks` / `rnd-normals`**: A number from 0 to 1 of a
	state and the next state, so many of a seed, and so many spread as a bell
	is, of mean 0 and spread 1.

	*	`(rnd-next state) -> (number state)`

	*	`(rnd-picks seed n) -> (number ...)`

	*	`(rnd-normals seed n) -> doubles`

*	**`rnd-hash` / `rnd-hash-next` / `rnd-hash-unit`**: A hash of a cell
	of a grid, the next of one, and one as a number from 0 to 1: what a
	place of a world made as it is wanted is made of, the same every
	time.

	*	`(rnd-hash a b c) -> num`

*	**`rnd-name-seed` / `rnd-name-key`**: The seed of a name, the CRC-32
	of it in lower case with one space between words, so a world made of a
	name, a Drive circuit or a Trench, is the same for anyone told it.

	*	`(rnd-name-seed name) -> num`

*	**`rnd-unit` / `rnd-between` / `rnd-way`**: Of `(random)`, of no seed: a
	number from 0 to 1, one between two, and a way of length 1, as likely any.

	*	`(rnd-between lo hi) -> double`

	*	`(rnd-way) -> doubles`

## Polygon Sets

`lib/math/polygon.inc`: set logic of polygons, each set a list of fixed
point paths as `(:fpoly)` fills them, exact in whole numbers, the work of a
band native.

*	**`poly-op` / `poly-union` / `poly-intersect` / `poly-difference` /
	`poly-xor`**: What is in both sets, either, the first only, or one only,
	as paths.

	*	`(poly-op op a b [mode_a mode_b]) -> paths`

	*	`(poly-union a b [mode_a mode_b]) -> paths`

*	**`poly-hit?`**: Whether two sets touch, native.

	*	`(poly-hit? a b [mode_a mode_b]) -> :t | :nil`

*	**`poly-area` / `poly-hull` / `poly-sweep`**: The area filled, the convex
	hull, and what a shape covers moved along a line.

	*	`(poly-area paths) -> fixed`

	*	`(poly-hull paths) -> path`

	*	`(poly-sweep shape points) -> paths`

*	**`poly-segs` / `poly-raw` / `poly-num` / `poly-fixed`**: Helpers; the
	natives `poly-band` `poly-cuts` `poly-lines` `poly-rings` `poly-scan`
	`poly-setup` `poly-hit`; `+poly_op_union` and the other ops.

Detail: `docs/ai_digest/polygon_sets.md`.

## Physics Worlds, Movers and Collision

`lib/physics/`: a world of things that move, tumble and meet, by kicks and
shoves, not a solver; what two things do as they meet is the app's.

*	**`Physics`**: A world of things, `lib/physics/world.inc`: each a mesh
	baked to its bound, a body of a `Mover` and bodies of a `Collide`, with a
	handler for each two kinds that meet.

	*	`(Physics wrap cell [every roam]) -> physics`

	*	`(. physics :bake verts [stride]) -> shape`

	*	`(. physics :add kind place shape :type t [:mask m :every n :scale s :vel v
		:tumble :t :spin spin :shove d :turn q :follow q :mass m :info x ...])
		-> thing`

	*	`(. physics :on kind_a kind_b fnc) -> physics`

	*	`(. physics :step dt) -> physics`

*	**`:remove` / `:info` / `:shape` / `:scale` / `:follow` / `:move` /
	`:meet`**: A thing let go of or changed; `:move` and `:meet` the two
	halves of a step.

*	**`:sense` / `:unsense` / `:senses` / `:gather` / `:keep` / `:flock`**: A
	ball round a thing that says what is in it, told to a handler, gathered
	as all the pairs of two kinds, or kept.

	*	`(. physics :sense thing kind reach [mask every]) -> id`

	*	`(. physics :gather kind_a kind_b) -> nums`

	*	`(. physics :keep sense) -> nums`

*	**`:boxes`**: Two kinds of boxes kicked apart at their corners by the
	sweep itself, no handler run.

	*	`(. physics :boxes kind_a kind_b bounce grind [lean bias most]) -> physics`

*	**`:fix` / `:unfix`**: Fixed things in groups, a chunk of a static
	environment added and let go of together.

	*	`(. physics :fix group kind place shape :type t [:mask m :scale s :turn
		q :spin spin :still :nil :of thing]) -> id`, `:spin` and `:still :nil`
		for walls of a thing the app moves, and `:of` that thing, knocked by
		what meets them.

*	**`:ground`**: The numbers all fixed things have, their bounce, as `(. mover :set)`.

	*	`(. physics :ground key val ...) -> physics`

*	**`:near` / `:within` / `:cast` / `:view` / `:ways`**: The things near a
	place, in a region, along a ray, or seen by an eye.

	*	`(. physics :near p r [mask]) -> ((thing depth way) ...)`

	*	`(. physics :cast from way far [r mask]) -> :nil | (thing t)`

	*	`(. physics :view eye sides far [mask sensors p half]) -> nums`

*	**`:kind` / `:body` / `:bound` / `:aabb` / `:mover` / `:collide`**: Of a
	thing, and the world's own Mover and Collide.

*	**`:part` / `:part_at` / `:unpart`**: Another bound of a thing, of its own
	turn and place on it, for one that no one box or ball fits.

	*	`(. physics :part thing bound [turn offset]) -> part`

*	**`:sleep` / `:wake` / `:asleep?`**: A thing left where it is, costing a
	step nothing, till it is woken.

*	**`Mover`**: The one way things move, `lib/physics/move.inc`: a place, a
	velocity, a kick and a shove still to take up, a spin and a turn, each
	body with its own mass, damping, speed, bounce, grind and grip.

	*	`(Mover [wrap]) -> mover`

	*	`(. mover :add place [vel spin shove]) -> id`

	*	`(. mover :set id key val ...) -> mover`

	*	`(. mover :impulse id dv) -> mover`

	*	`(. mover :shove id d [as_now]) -> mover`

	*	`(. mover :hit a b way depth ra rb [ease arm_a arm_b]) -> closing`

	*	`(. mover :boxes a b way depth ha hb bounce grind) -> mover`

	*	`(. mover :step dt) -> mover`

*	**`:push` / `:spin` / `:face` / `:attract` / `:remove` / `:place` /
	`:vel` / `:mass` / `:block`**: The Mover's other methods; with
	`move-add-to`, and the natives `move-step`, `move-attract`,
	`move-flock`, `move-hit` and `move-boxes`.

*	**`Collide`**: Bodies in a grid of space with no edge,
	`lib/physics/collide.inc`: a ball `(:sphere r)` or a turned box `(:box hx
	hy hz)`, a type and a mask, sensors, owners of many bodies, an app's
	exact test, and touches spread over calls.

	*	`(Collide cell [wrap]) -> collide`

	*	`(. collide :add centre bound type [sensor turn mask]) -> id`

	*	`(. collide :attach owner centre offset bound type [sensor turn fit
		mask]) -> id`

	*	`(. collide :move id centre) -> collide`

	*	`(. collide :pairs [narrow_fn]) -> ((a b depth way stands) ...)`

	*	`(. collide :cast from way far [r mask]) -> :nil | (id t)`

*	**`Collide` methods**: `:remove` `:detach` `:bodies` `:owner` `:sensor?`
	`:big?` `:turn` `:move_owner` `:hold` `:turn_held` `:reshape` `:reflat`
	`:refile` `:stale` `:bake` `:add_shape` `:narrow` `:shape` `:exact?`
	`:every` `:every_new` `:centre` `:bound` `:reach`
	`:turned` `:aabb` `:aabb_owner` `:apart` `:near` `:within` `:holds?`
	`:view` `:ways` `:keep` `:routes` `:bounces`.

*	**`collide-bits` / `collide-after` / `collide-reach` / `collide-near-of`
	/ `collide-local` / `collide-world` / `collide-holds`**:
	Its helpers; the natives `collide-extent` `collide-meet`
	`collide-pairs` `collide-file` `collide-look` `collide-view`
	`collide-turns` `collide-within` `collide-cast`, `lib/physics/lisp.vp`;
	`:cast` in pieces of four cells, the nearest first, done at the first
	its best is met in.

*	**`table-window` / `Table-game` / `Table-match` / `table-main` /
	`Table-think` / `table-thinks`**: A game of two sides at a board,
	`lib/table/`, `docs/lisp/table.md`: the board, its table, lamp, clock and
	sets in 3D, the views, undo and redo, who plays, games to look at, and the
	thinkers. A game brings its men, its rules and its window's name. Chess,
	Draughts and Backgammon are played at it.

*	**`nest-of` / `nest-ray` / `nest-within` / `nest-met` / `nest-touch` /
	`Nest`**: Boxes in boxes, `lib/nest/nest.inc`, `docs/lisp/nest.md`: what a
	line goes through and what a place is near, of any number of things that
	may move. Rows of eight floats, the same for Lisp, VP and a shader. A big
	thing's parts, a wreck's sections, a hull's solids are found by it; the
	many small bodies of one space are a `Collide`'s.

	*	`(nest-of lohi [ids]) -> rows`, of boxes six doubles each

	*	`(nest-ray rows from way far) -> ((along id) ...)`, the nearest first

	*	`(nest-within rows low high) -> (id ...)`

	*	`(nest-met rows row from way far) -> :nil | row`, `(nest-touch rows
		row low high) -> :nil | row`, `(nest-leaf rows row) -> id`, one at a
		time, `far` less as something is met

	*	`(nest-cut boxes) -> (ids firsts)`, `(nest-rows ids firsts)`,
		`(nest-fit rows boxes)`: put in order and cut for a ray, laid out, and
		fitted, which alone is done as things move

	*	`(nest-links rows) -> links`, the row to go on to for each of eight
		ways a ray may go, for a shader

	*	`(Nest) -> nest`, `lib/nest/boxes.inc`: `(. nest :put lo hi) -> id`
		`:move` `:drop` `:span` `:ids` `:box` `:rows`

*	**`Hull` / `Hulls`**: A mesh of many solids met as it is drawn,
	`lib/physics/hull.inc`: the bound of each solid baked to cull by, the
	planes of its faces the answer.

	*	`(mesh-solids verts stride) -> (doubles ...)`, `(Hull solids [deep
		baked]) -> hull`, `(Hulls) -> hulls`

	*	`(hull-bake solids [deep]) -> (shape shapes planes)`, most of what it
		takes to make a `Hull`, lists and arrays an app can keep and give
		back as `baked`

	*	`(hull-boxes ((mid half [turn]) ...)) -> (shape shapes planes)`, the
		`baked` of a thing that is only boxes, nothing to work out

	*	`(. hulls :put hull model [round]) -> id`, of a `Hull`, or of other
		`Hulls`, a thing of many, one bound to what it is in; `round`, one
		that turns about its z, bounded however it is turned

	*	`(. hulls :meet from way) -> :nil | (t id ...)`, `(. hulls :near at r)
		-> :nil | (depth out id ...)`, the path of ids to what is met

	*	`(. hulls :refit id)`, after what is in it moves, comes or goes

*	**`bound-bake` / `bake-place` / `bake-mesh` / `bake-of` / `bake-str` /
	`+bake_bytes`**: The bound of a mesh made once, the least of two boxes and
	a ball, in a farm's child and sent as bytes.

	*	`(bound-bake verts [stride]) -> (centre turn bound)`

	*	`(bake-mesh verts stride [centred shape]) -> str`, `shape` what
		`(bound-bake)` gave of them already

	*	`(bake-of data) -> (shape reach)`

*	**`Touches`**: What a body is touching, for the sound of a bump: a key
	comes in only as it arrives, let go after a hold.

	*	`(Touches [hold turn]) -> touches`

	*	`(. touches :update now keys [ways]) -> (key ...)`

*	**`Jointed`**: Things made of parts held together by hinges and ball joints,
	with motors, `lib/physics/jointed.inc`: a robot, a crane, a trailer. A
	solver, where a `Mover` is none: boxes that stand on boxes, `:part`
	`:hinge` `:ball` `:drive` `:roll` `:solids` `:kick` `:step`, `:shapes`,
	what a part meets the solids and the other parts by, `:press`, how hard it
	is pressed, and `:under`, what solid is straight under a place and the way
	out of it. Its small steps are a kernel,
	`lib/physics/jointed.shader`, that steps many alike in one run, on the CPU
	or the GPU. `docs/lisp/physics.md`.

	*	`(Jointed [pull]) -> jointed`

	*	`(. jointed :state) -> (state middles)`, `(. jointed :run state_of dt) ->
		state_of`, `(. jointed :took state_of)`: the three parts of a `:step`, so
		the middle one may be done by another made alike, on another node, to the
		bit. `(. jointed :forget)` has it take its grips anew.

	*	`(solid-stand solid) -> (low high at half turn)`, a solid, `(at half
		[turn])`, with the box square to the world that it is in; and
		`(stands-floats (stand ...)) -> floats`, some of those as the kernel
		has them.

*	**`crowd-make` / `crowd-step` / `crowd-free`**: Many things, each a
	`Jointed`'s, stepped at once on the GPU, thousands of robots,
	`lib/physics/jointed_gpu.inc`: one of each kind made in a `Jointed`, and
	so many of those on the solids. A `+crowd` record, its buffers, laid out
	as `lib/physics/jointed_rows.inc` has them, for the app's own kernels to
	write and read. `:nil` with no GPU, or one that does not build the solver
	in a while.

	*	`(crowd-make worlds many solids dt steps [joints_least]) -> :nil |
		crowd`

	*	`(crowd-step crowd) -> ticket`, given to the GPU and not waited for

	*	`(crowd-free crowd)`

Detail: `docs/lisp/physics.md`, `docs/lisp/move.md`, `docs/lisp/collide.md`.

## What Can Be Wrecked

`lib/wreck/`: scenery shot down, a building or what is like one, whole till it
is hit, then its parts, on a `Physics` world of its own, held up or not.

*	**`Wreck`**: The class an app makes its own over, `lib/wreck/wreck.inc`,
	giving its ground, `:height` `:land`.

	*	`(Wreck render ids [vertex shape]) -> wreck`

	*	`(. wreck :whole id b n masses)` `(. wreck :make-tree masses tree)`

	*	`(. wreck :aim from way far [past without]) -> :nil | (along whole)`,
		`past` the small pieces, and through what is of the types of the mask
		`without`

	*	`(. wreck :ready at far time) -> :t | :nil`, a shot on its way

	*	`(. wreck :blast at [far]) -> broke`

	*	`(. wreck :step dt now)` `(. wreck :batches)`

	*	`(. wreck :draws vals pvals pics files own_files [seen wide from
		whole_pvals]) -> draws`, `own_files` the shaders of the app's own
		batches, `whole_pvals` the values of what has lost nothing

*	**`wreck-kick` / `wreck-celled` / `wreck-rec` / `wreck-wake` /
	`wreck-gone` / `wreck-hand` / `wreck-break` / `wreck-tree-break` /
	`wreck-pulverise?`**: For a class made over `Wreck` that has things of its
	own in the world, trees or lamps: the velocity a blast throws a part at,
	its leaves as they are carried, its record kept, a thing woken and
	falling, no more, about to be opened, or broken a rung down, and is a
	blast one that makes dust.

	*	`(wreck-kick wreck v at blast) -> doubles`

	*	`(wreck-celled wreck ((key insts) ...) [from]) -> ((key insts cell)
		...)`, and `(wreck-groups wreck rec)`, those of a part there is

	*	`(wreck-rec wreck thing rec)`, `(wreck-wake wreck thing rec vel
		[turn])`, `(wreck-gone wreck thing rec)`, `(wreck-hand wreck thing)`

	*	`(wreck-break wreck thing blast) -> :t | :nil`, `(wreck-tree-break
		wreck thing rec blast [few])`, `(wreck-pulverise? wreck blast) -> :t |
		:nil`

*	**`wreck-joined` / `wreck-joined-cells`**: The cells of a mass that are held
	where nothing is held up by what is under it, as in space: joined to one
	of its `:anchors` by two ways at least. Of a wreck's mass, `:nil` if the
	app anchors none of it, or of the numbers of one.

	*	`(wreck-joined wreck mass [again]) -> :nil | nums`

	*	`(wreck-joined-cells perim floors wcells bcells ni nj anchors) -> nums`

*	**`wreck-spin-pull`**: The pull of a frame that turns, for `(:gravity)` of a
	wreck that lives in it, a station's ring.

	*	`(wreck-spin-pull spin centre axis) -> lambda`, the pull itself, `(pull
		place velocity) -> acceleration`

*	**`Budget`**: How much of a scene is broken up and how much more may be,
	`lib/wreck/budget.inc`: one sweep over all of its wrecks a frame lets go
	of what is loose and too far off or over the most, and counts the rest.

	*	`(Budget loose_most parts_most [go_most]) -> budget`

	*	`(. budget :sweep ((wreck masses) ...) near far [fnc]) -> budget`,
		`masses` those that are open, `:nil` for all

	*	`(. budget :room? parts) -> :t | :nil`, can what is of so many parts be
		opened; `(. budget :over parts) -> num`, how many have to go first, and
		`(. budget :busy) -> num`, how many there are

*	**`wreck-tree`**: An app's tree of parts made flat, to keep or to send,
	its leaves instances of shapes, `lib/wreck/tree.inc`; `(wreck-join
	insts axes)` those in line made one, for its look while whole.

	*	`(wreck-tree nodes cuts) -> (keys names masses snames)`

	*	`(wreck-tree-moved flat by id [step]) -> flat`

	*	`(wreck-inst at turn size kind id start u0 v0 ci cj) -> doubles`

	*	`(wreck-mask inst shown) -> doubles`, an instance that hides the faces
		of its shape that are not of the bits of `shown`

	*	`(wreck-inst-turn inst) -> doubles`, its turn, w x y z, and `(wreck-box
		lohi ps) -> :nil | (lo hi)`, the box round some sections of a mass, of
		the boxes of them all, `lib/wreck/format.inc`

Detail: `docs/lisp/wreck.md`.

## Bones and Walks

`lib/physics/`: the joints of a machine, a mech's legs, body and arms, a tank's
turret and gun, and the walk of one on two legs. What is drawn is rigid, a
mesh a bone, so nothing is skinned.

*	**`bones-make` / `Rig`**: A skeleton shared by all of a kind, and one
	machine's, each bone's turn from how its parent is turned, posed in the
	world, `lib/physics/bones.inc`.

	*	`(bones-make ((name parent at) ...)) -> bones`, `(Rig bones) -> rig`

	*	`(. rig :turn name turn)`, `(. rig :pose at turn [held])`, `held` the
		`(place turn)` of each bone a physics world has where it is, `:nil` for
		the rest, `(. rig :reach upper lower to way [end]) -> place`, two bones
		reaching for a place,
		`(. rig :place name [at]) -> doubles`, `(. rig :way name)`, `(. rig
		:each (lambda (name at turn) ...))`, `(. rig :off name)`, one shot off
		and all joined on by it.

	*	`(limb-reach from to a b way) -> (joint end)`, `(limb-turn from to
		ahead) -> doubles`

	*	`(rig-aim at) -> (turn lift)`, a turret's turn and lift to look at a
		place in its frame; `(rig-slew from to most) -> angle`, the short way
		round, no faster than it turns.

*	**`battery-...`**: Guns that turn and lift on a host, clear of it by a table
	made of its own triangles, `lib/physics/battery.inc`, `docs/lisp/rig.md`.

	*	`(battery-host verts stride)`, the host's triangles, and
		`(battery-clear make at up host [out mount]) -> doubles`, the least
		the guns lift each way round to clear them, or with `out` to fire;
		`(battery-between ways) -> doubles`, those for a turn between two.

	*	`(battery-facing up) -> quat`, a mount's turn on its host, standing out
		of it the way up; `(battery-new make at mount clear fire [own]) -> b`.

	*	`(battery-aim b at turn place) -> (yaw lift)`, to look at a place, its
		host there and turned so; `(battery-turn b yaw lift dt) -> b`, toward
		it, clear of its host all the way; `(battery-least ways yaw) ->
		double`, the least the guns lift turned so.

	*	`(battery-muzzles b at turn) -> ((at way) ...)`, `(battery-places b
		[frame]) -> ((at turn) ...)`, its base, house and guns, and
		`(battery-pose b) -> (house_turn guns_at guns_turn)` in its host's
		frame.

*	**`Gait`**: A walk whose feet are set on the ground and left there till
	they are lifted, so none slides, and how the hips ride on them,
	`lib/physics/gait.inc`.

	*	`(Gait apart stride lift high) -> gait`, `(. gait :step x z yaw speed
		dt ground) -> :nil | (side at)`, `(. gait :feet)`, `(. gait :hips x z)
		-> (at lean)`

Detail: `docs/lisp/rig.md`.

## Navigation, Routes and Paths

`lib/nav/`: a thing that goes somewhere, a player, a fish, a craft or a
tour guide, its ways of routing, aiming, avoiding and turning plugins of
its own.

*	**`Nav`**: Told where it is, which way it faces and where to go, it finds
	its way and keeps to it; what is its own is a property, `:route_fn`
	`:refine_fn` `:next_fn` `:aim_fn` `:avoid_fn` `:speed_fn` `:up_fn`
	`:move_fn` `:arrive_fn` `:stuck_fn`.

	*	`(Nav at way [up]) -> nav`

	*	`(. nav :go to [via]) -> nav`

	*	`(. nav :step dt) -> nav`

	*	`(. nav :routed path [more]) -> nav`

	*	`(. nav :state [state]) -> state | nav`

*	**`:refine` / `:check` / `:right` / `:matrix`**: A path made fit, and the
	Nav's frame.

*	**`nav-route-line` / `nav-route-graph`**: Routes, straight through the
	places by the way, or of least cost over a graph.

	*	`(nav-route-graph nav from to via) -> path`

*	**`nav-next-tour` / `nav-next-wander`**: Where to go next: round a tour,
	or about a home.

*	**`nav-aim-follow` / `nav-aim-seek` / `nav-aim-pointer` /
	`nav-turn-pointer` / `nav-stick`**: What to steer at: along a path,
	straight at a goal, or a player's stick.

	*	`(nav-aim-follow nav dt) -> :nil | place`

*	**`nav-avoid-field` / `nav-avoid-cone` / `nav-move-field` /
	`nav-field-slope` / `nav-field-clear` / `nav-side`**: Steering round or
	over what is in the way, and kept out of it.

*	**`nav-speed-cruise` / `nav-up-free` / `nav-up-level` / `nav-up-lean`**:
	How fast, and which way is up: free, level, or leant into a turn.

*	**`nav-turn-to` / `nav-settle`**:
	Turning as a thing of weight does, a damped spring.

*	**`helm-stick` / `helm-turn` / `helm-vel` / `helm-way`**: A craft flown by
	hand, any way up, `lib/nav/helm.inc`, Fleet's and Voxel's: the pointer is
	the stick, and keys thrust it along its own ways. What is flown keeps its
	turn, a quaternion, its spin about its own right, up and back, and its speed
	its own right, up and on: a spin about its back is a roll to the left.

	*	`(helm-stick s dead) -> double`

	*	`(helm-turn turn spin asked ease dt) -> (turn spin)`

	*	`(helm-vel vel asked change ease) -> doubles`

	*	`(helm-way turn vel) -> doubles`

*	**`graph` / `graph-node` / `graph-link` / `graph-route`**: A graph of
	places and links, `lib/nav/graph.inc`, and the route of least cost, A*.

	*	`(graph) -> graph`

	*	`(graph-link g a b [one_way]) -> g`

	*	`(graph-route g from to [cost_fn]) -> :nil | (node ...)`

	*	`(graph-nearest g at [ok_fn]) -> :nil | node`

*	**`graph-unlink` / `graph-place` / `graph-links` / `graph-size` /
	`graph-places`**: Graph helpers.

*	**`nav-path-resample` / `nav-path-smooth` / `nav-path-on` /
	`nav-path-ahead`**: Paths, `lib/nav/path.inc`: made even, smoothed, and a
	cursor along one with the place so far ahead of it.

	*	`(nav-path-resample pts step) -> (doubles ...)`

	*	`(nav-path-on pts at cursor look) -> cursor`

	*	`(nav-path-ahead pts cursor far) -> doubles`

*	**`nav-path-way-at` / `nav-path-length` / `nav-path-past`**: Path
	helpers.

*	**`flood` / `flood-from` / `flood-go` / `flood-way` / `flood-count` /
	`flood-visit` / `flood-lost`**: All that can be come to from a start,
	the nearest first, by a table of what each step adds to a state,
	`lib/nav/flood.inc`, native; a step that is `+flood_each` is asked for.

	*	`(flood adds nodes [unit most opens held spends edged]) -> flood`

	*	`(flood-from flood state) -> flood`

	*	`(flood-go flood [row many]) -> num`

	*	`(flood-way flood i) -> (step ...)`

*	**`maze-dug` / `maze-grown`**: Mazes on such a table, of a seed,
	`lib/nav/maze.inc`, native.

	*	`(maze-dug adds been rnd) -> (opened rnd)`

	*	`(maze-grown adds been live branch rnd) -> (opened rnd)`

Detail: `docs/lisp/nav.md`.

## Motion: Animated Vector Scenes

`lib/motion/`: a 2D scene graph of vector figures moved by components, run
by time and drawn by a rostrum with a camera.

*	**`Rostrum`**: The top of a tree of figures, its picture size and
	camera; each tick its world steps, components run, meetings fire.

	*	`(Rostrum width height [focus seed]) -> rostrum`

	*	`(. rostrum :tick dt) -> rostrum`

	*	`(. rostrum :draw canvas [view]) -> rostrum`

	*	`(. rostrum :copy) -> rostrum`

	*	`(. rostrum :advance secs) -> rostrum`

*	**`:random` / `:world` / `:polygons` / `:box` / `:collide`**: Its other
	methods; the `rostrum-...` functions are its helpers, but for
	`(rostrum-walk rostrum) -> figures`, every figure under it in the order a
	tick comes to them, a parent before its children.

*	**`Figure`**: A flat thing, an outline with a fill and a stroke, or a
	group, placed, turned and scaled about a pivot; its attributes are `:fig_`
	properties.

	*	`(Figure [name]) -> figure`

	*	`(. figure :add comp ...) -> figure`

	*	`(. figure :add_node child) -> figure`

	*	`(. figure :set_place key val ...) -> figure`

	*	`(. figure :set_outline outline) -> figure`

	*	`(. figure :kill) -> figure`

*	**`:set_children` / `:sub_node` / `:set_width` / `:set_trim` / `:flat` /
	`:glow` / `:local` / `:update`**: Its other methods; with `comp-turn`,
	`comp-over` and `figure-tree-changed`.

*	**`Tween` / `Wait` / `Rate` / `Wave` / `Follow` / `Points` / `Tie` /
	`Body` / `Cues` / `Shake` / `Emit` / `Custom`**: Components, each an env
	of its own and an update, that change any attribute and say what to do
	when over.

	*	`(Tween key to secs [ease then wait]) -> comp`

	*	`(Follow line secs [ease then wait]) -> comp`

	*	`(Body world thing [scale ox oy]) -> comp`

	*	`(Cues comp ...) -> comp`

	*	`(Custom fnc [then]) -> comp`

*	**`motion-mix` / `motion-set` / `points-line`**: Component helpers.

*	**`ease-linear` / `ease-in` / `ease-out` / `ease-in-out` / `ease-in3` /
	`ease-out3` / `ease-back` / `ease-anticipate` / `ease-bounce` /
	`ease-elastic`**: How a change goes over its time.

	*	`(ease-in-out u) -> fixed`

*	**`outline-svg` / `outline-text` / `Morph` / `morph-at`**: Outlines from
	an SVG path or words, and one outline into another.

	*	`(outline-svg d) -> outline`

	*	`(outline-text text font_name size) -> outline`

	*	`(Morph from to) -> morph`

	*	`(morph-at morph u) -> outline`

*	**`outline-mono` / `outline-box` / `outline-centred` / `outline-fold` /
	`outline-dashes` / `outline-flat` / `morph-...`**: Outline and morph
	helpers.

	*	`(outline-flat outline fill stroke radius join cap1 cap2 [trim dash])
		-> (fills strokes box)`

*	**`iframe-sent` / `iframe-write` / `iframe-outlines` / `iframe-read`**:
	A scene as bytes on a stream, read on another node as a scene that goes
	on as the first would have; `iframe-...` helpers.

	*	`(iframe-write stream rostrum sent) -> stream`

	*	`(iframe-read stream outlines) -> rostrum`

*	**`Chart`**: A line chart figure whose lines ease to new series.

	*	`(Chart width height title [invert fmt window step_fmt]) -> chart`

	*	`(. chart :set series [span range name]) -> chart`

	*	`(. chart :draw canvas dt) -> :t | :nil`

*	**`chart-range` / `chart-label` / `chart-say`**: Chart helpers.

Detail: `docs/ai_digest/motion.md`.

## Race Plans

`lib/nav/race_plan.inc`: a circuit seen from above as data, `(:plan width height
layers)`, each layer `(:fill argb path)` or `(:stroke argb metres pixels least
join cap path)`, drawn at any size, with its cars as dots.

`lib/nav/race_records.inc`: the records of a race that more than one app reads,
each an `(enums)`: `+race_start`, a race begun, `+racer`, a car of a frame,
`+entry`, a driver kept, `+roster`, a file of them, and `+training`, a
training's file, a roster and what it last published.

*	**`plan-fit` / `plan-point`**: The scale and offset of a plan in a
	canvas, and a place of it there.

	*	`(plan-fit plan width height margin) -> (scale x y)`

	*	`(plan-point fit x y) -> (x y)`

	*	`(plan-place fit x y) -> (x y)`, the other way, doubles

*	**`plan-draw`**: Draws its layers.

	*	`(plan-draw canvas plan fit)`

*	**`plan-dot`**: A car as a dot.

	*	`(plan-dot canvas fit x y argb rim [size])`

*	**`plan-join` / `plan-cap`**: A stroke's join and cap by name.

*	**`Minimap`**: A plan in the top right corner of a game's picture, on a dark
	back that fades out at its edge, and over it where all there is of the
	race is, `lib/nav/race_map.inc`.

	*	`(Minimap) -> minimap`, `(. minimap :plan plan lo)`, `lo` where in the
		world its corner is, `(. minimap :place backdrop (w h)) -> :t | :nil`,
		`(. minimap :hide)`

	*	`(. minimap :clear)`, `(. minimap :dot x z argb [rim size])`, `(. minimap
		:show)`: the dots of a frame

	*	`(. minimap :point x z) -> (x y)`, `(. minimap :on_picture id rx ry) ->
		:nil | (rx ry)`, `(. minimap :world rx ry) -> :nil | (x z)`: a place of
		the world on it, and the place a pointer is at

	*	`(. minimap :mine? id) -> :t | :nil`: is a view of an id its own

*	**`map-canvas` / `map-back`**: Its parts, for a map of an app's own: a clear
	canvas so many pixels each way, to go over a picture, and the dark back
	drawn on it.

	*	`(map-canvas px) -> canvas`

	*	`(map-back canvas size)`, `size` a fixed

Detail: `docs/lisp/plan.md`.

## The Shader Language

Shaders written as s-expressions, checked and typed once, then made into
GLSL, MSL, SPIR-V or VP native code, so one file runs on any GPU or on the
CPU of a node that has none.

*	**`shader-load` / `shader-compile` / `shader-read`**: A checked, typed
	program from a file, from a list of forms, and the forms of a stream. A
	fault is thrown with the form at fault.

	*	`(shader-load file) -> program`

	*	`(shader-compile forms [head_only]) -> program`

	*	`(shader-read stream) -> forms`

*	**`shader-text` / `shader-from-text` / `shader-full`**: The source with
	its imports gathered, a program from text, and the rest of a program
	that was loaded head only.

	*	`(shader-text file) -> str`

	*	`(shader-from-text str) -> program`

	*	`(shader-full program) -> program`

*	**`shader-pair`**: A vertex shader and a pixel shader checked to go
	together, every varying the pixel shader reads given by the vertex one.

	*	`(shader-pair vertex pixel) -> (vertex pixel)`

*	**`shader-stage` / `shader-layout`**: What kind a program is, and the
	layout of its inputs block.

	*	`(shader-stage program) -> :pixel | :vertex | :func | :kernel`

	*	`(shader-layout program) -> (size (name type offset) ...)`

*	**`shader-funcs` / `shader-func` / `shader-attrs` / `shader-instances` /
	`shader-vertex-attrs` / `shader-varyings` / `shader-buffers`**: What a
	program declares, each a list of names and types.

*	**`shader-reversed` / `shader-seen`**: Whether a vertex shader's depth is
	reversed, `(defreversed)`, 1 near and 0 far, and whether a pixel shader is
	seen through, `(defseen)`, hidden by what is nearer but hiding nothing.
	Every pair of a frame drawn by depth is the one way.

	*	`(shader-reversed program) -> :t | :nil`

	*	`(shader-seen program) -> :t | :nil`

*	**`shader-textures` / `shader-texture-mips` / `shader-const`**: What a
	program reads: the names of its pictures, a mask of their mips, and a
	constant's value, `:nil`, a number or a string.

*	**`shader-pack` / `shader-repack` / `shader-unpack` / `shader-range`**:
	The inputs block, packed from `(name val)` pairs, packed again with only
	the values that changed, read back, and a kernel's range set in it.

	*	`(shader-pack program [((name val) ...)]) -> block`

	*	`(shader-repack program block had vals) -> block`

	*	`(shader-unpack program block) -> ((name val) ...)`

	*	`(shader-range program block from to) -> block`

*	**`shader-dim` / `shader-size` / `shader-double` / `shader-texture`**:
	Helpers for the size of a type, a number as a double, and a pixmap as a
	picture.

*	**`shader-key` / `shader-make` / `shader-sweep`**:
	The hashes made code is kept under, by its source and by the back end
	that made it, and the clearing of what is out of date.

*	**`shader-glsl` / `shader-glsl-pair`**: GLSL text, a fragment shader,
	or a vertex and fragment shader that go together.

	*	`(shader-glsl program) -> str`

	*	`(shader-glsl-pair vertex pixel) -> (vertex_text fragment_text)`

*	**`shader-msl` / `shader-msl-kernel` / `shader-msl-pair` /
	`shader-msl-vertex`**: Metal Shading Language text.

	*	`(shader-msl program) -> str`

	*	`(shader-msl-pair vertex pixel [flat]) -> (vertex_text fragment_text)`

*	**`shader-spirv` / `shader-spirv-kernel` / `shader-spirv-pair` /
	`shader-spirv-vertex`**: SPIR-V modules for Vulkan, the words made here
	with no outside compiler.

	*	`(shader-spirv program) -> str`

	*	`(shader-spirv-pair vertex pixel [flat]) -> (vertex_module fragment_module)`

	The `glsl-`, `msl-`, `spv-` and `sv-` functions are the workings of
	each back end, and the `sh-` ones those of them all.

*	**`shader-vp` / `shader-vp-vertex` / `shader-vp-fill` /
	`shader-vp-kernel` / `shader-vp-pipeline`**: Native code for the CPU
	the node runs on, assembled the first time and kept.

	*	`(shader-vp program) -> (shade frame_size)`

	*	`(shader-vp-kernel program) -> (kernel frame_size)`

	*	`(shader-vp-pipeline vertex pixel) -> pipeline`

*	**`shader-vp-frame` / `shader-vp-draw` / `shader-vp-draw-rows` /
	`shader-vp-argb` / `shader-vp-pixels`**: A pixel shader run over a tile,
	onto a pixmap or as pixels.

	*	`(shader-vp-frame program native [((name val) ...)]) -> frame`

	*	`(shader-vp-draw native frame pixmap x y x1 y1 [height alpha]) -> :nil | pixmap`

*	**`shader-vp-draw-tris` / `shader-vp-depth` / `shader-vp-place` /
	`shader-verts`**: Triangles drawn on a pixmap by the CPU, with a depth
	buffer.

	*	`(shader-vp-draw-tris pipeline verts tris pixmap depth [vvals pvals cull
		tri_size x y x1 y1 depth_y]) -> pixmap`

	*	`(shader-vp-depth width height) -> depth`

	*	`(shader-vp-order count) -> nums`, the `tris` of a mesh that is its
		vertices three at a time, 0 to count less 1, kept, not to be changed

*	**`shader-verts-str` / `doubles-str`**: The bytes of a floats of vertices, and
	of a doubles, every bit kept, to send in a message; `(push (doubles) str)`
	is the doubles again.

	*	`(shader-verts-str floats) -> str`, `(doubles-str doubles) -> str`

*	**`shader-vp-run` / `shader-vp-run-slices`**: A kernel run on the CPU over a
	range of indices, at once, or `slice` of them at a time with the node's
	other tasks given a turn between.

	*	`(shader-vp-run program native frame from to (str | nums ...)) -> :nil`

	*	`(shader-vp-run-slices program native frame from to (str | nums ...)
		slice) -> :nil`

*	**`shader-vp-func`**: A function of a file of functions as a native
	function Lisp calls, numbers, vectors and matrices in and out.

	*	`(shader-vp-func program name) -> func`

*	**`lib/gpu/shaders/`**: Shader files to import or draw with: `noise`,
	`sdf`, `sphere`, `sun`, `lights`, the lit and vertex shaders of meshes,
	of bolts and of trails, the sky, the moon, and the mean of sub-frames;
	`paint`, a metallic paint under a clear coat, `beacon`, a lamp with a
	beam that turns in it and what it lights, `spark`, how a hot streak
	glows, and `flat_lit`, a part all one colour.

Detail: `docs/ai_digest/shader_language.md`.

## Bolts, Particles, Fires and Planets

`lib/gpu/`: what a game's picture has in it besides its things, each given as
draws of a `Render-tris`, its mesh told to that the once.

*	**`Particles`**: Many small pieces thrown out and moved by the GPU, all of a
	kind one draw, `lib/gpu/particles.inc`: the kinds are the numbers of their
	meshes in `meshes`, and a piece lasts `life` seconds. The pixel shader is
	the app's, or `+particle_puff_lit`.

	*	`(Particles meshes life) -> particles`

	*	`(. particles :add kind seconds pieces) -> particles`

	*	`(. particles :draws seconds vvals pvals pictures files [cull]) ->
		draws`, a cull of `:none` for a disc or a puff

	*	`(. particles :trim seconds [upto])`, `(. particles :clear)`,
		`(. particles :count) -> num`

*	**`particle-piece`**: A piece: where from, its velocity, the axis it spins
	about, how fast, how big, and when it was born.

	*	`(particle-piece from vel axis spin size born) -> doubles`

	*	`(particle-trail out from to gone seconds dt apart most size [drift
		spread least]) -> gone`, the pieces a thing leaves behind it in a step,
		put in `out`, as far apart at any frame rate; `gone` kept for the next.

*	**`particle-shard-mesh` / `particle-streak-mesh` / `particle-speck-mesh` /
	`particle-disc-mesh` / `particle-puff-mesh`**: The meshes of its kinds, for
	`(. render :mesh)` with `+particle_vertex`: a thin triangle that tumbles, a
	box drawn out along its way, a square and a round puff that face the eye,
	and a disc square to its axis.

	*	`(particle-shard-mesh) -> floats`

	*	`(grain-vals sun_light pillars_light) -> pvals`, puffs as grains of rock
		in the light of a sun and a glow

*	**`bolt-verts` / `missile-verts` / `bolt-draw` / `bolt-glow` /
	`glow-verts`**: Bolts of light and missiles, of any number of sides, spun
	either way, white hot at the head or the tail, and the glow about one, a
	mesh of its own, `lib/gpu/bolts.inc`.

	*	`(bolt-verts [sides]) -> floats`, `(missile-verts [sides]) -> floats`,
		`(glow-verts) -> floats`

	*	`(bolt-draw mesh lens eye at way wide long colour files [angle tip]) -> draw`

	*	`(bolt-glow mesh lens eye at way wide long colour files [most]) -> draw`

	*	`(bolts-draws shots lens eye files) -> draws` all there are in flight, a
		list of `(mesh at way wide long colour [angle tip])`

	*	`(bolts-glows shots mesh lens eye files) -> (going coming)` the glow of
		each, those going away from the eye and those coming toward it

	*	`(bolt-mark way true spread least more [wander]) -> doubles`, where a
		foe's shot goes by an eye, to be seen and not felt: at random just
		in front of it along the way it looks, `(bolt-past)`, or now and
		then at it, `(bolt-near)`; `(lead-at)` leads what moves.

*	**`arc-to` / `lead-at` / `arc-at` / `arc-vel` / `arc-trail`**: The flight of
	one, straight or lobbed to land on a place, or to meet what moves, and the
	discs its motor leaves, by `particle-trail`; `bolt-coming?`, whether one
	comes toward the eye.

	*	`(arc-to from to speed [pull far]) -> (vel took)`

	*	`(lead-at at vel from speed [far]) -> doubles`

*	**`light-of` / `lights-near` / `lights-vals`**: The nearest lights
	that come and go, bolts and flashes, as a shader's inputs,
	`lib/gpu/lights.inc`.

	*	`(lights-vals eight_lights) -> ((name val) ...)`

	*	`(beacons-vals four_beacons) -> ((name val) ...)`, lamps with a beam,
		for `beacon.shader`.

	*	`(beacons-as beacons ((at_name beam_name tone_name) ...)) -> ((name
		val) ...)`, few of them, each as inputs by an app's own names, for its
		`(beacon-one)`, so none comes or goes as others come near.

	*	`(lamps-vals lamps at) -> ((name val) ...)`, the four nearest a place of
		lamps that stay, `(at reach colour)`, for `lamps.shader`.

	*	`(lamps-row lamps at) -> doubles`, the same as numbers of an instance, so
		things by other lamps are of the one draw.

*	**`flashes-left` / `flashes-lights`**: Flashes, `(at born life bright
	[colour])` each, those not yet out, and each as a light, dying away.

	*	`(flashes-left flashes seconds) -> flashes`

	*	`(flashes-lights flashes eye seconds [colour]) -> lights`

*	**`sparks-throw`**: The shower off metal that is hit or blown up, shards
	that tumble and hot streaks, pieces of a `Particles`,
	`lib/gpu/sparks.inc`.

	*	`(sparks-throw sparks at seconds shards streaks [scale away small]) ->
		sparks`

*	**`Charge`** / **`charge-bars`** / **`gun-sight`** / **`shot-vel`**: What
	limits how fast a gun fires, a shot taking so much of it and it coming
	back once the gun is still, the gauges of a pair along the top of the
	view and of what is gathered between them, the sight, four arms round
	where a shot goes, and a shot's velocity from a gun beside the eye through
	what the sight is on, `lib/gpu/charge.inc`.

	*	`(Charge cost every pause back) -> charge`, `(. charge :ready? seconds
		[shots])`, `(. charge :spend seconds)`, `(. charge :step seconds dt)`

	*	`(charge-bars levels mesh files lens eye right up forward pixel
		spread_x spread_y at [scales]) -> draws`, `scales` what the whole of
		each stands for, 1 if not said

	*	`(count-bars counts colours mesh files lens eye right up forward pixel
		spread_x spread_y at) -> draws`, counts going down to none, `((left
		from) ...)`, a bar each under those, lit at none

	*	`(gun-sight way mesh files lens eye right up forward pixel at) ->
		draws`

	*	`(shot-vel from to own speed) -> doubles`

*	**`Trails`**: What a missile's motor leaves behind it, discs of exhaust as big
	and as far apart as it is long, `lib/gpu/trails.inc`.

	*	`(Trails mesh)`, `(. trails :meshes render)`, `(. trails :clear)`,
		`(. trails :count)`

	*	`(. trails :lay at way long last seconds dt) -> last`, each frame,
		last `:nil` for a new one

	*	`(. trails :draws seconds lens eye right up pixel) -> draws`

*	**`Blasts`**: What comes of a thing hit, burning and blown up, sparks,
	shards of its paint, a ball of fire, `Fires` and their smoke, in one,
	`lib/gpu/blasts.inc`.

	*	`(Blasts scale mesh)`, `(. blasts :meshes render)`

	*	`(. blasts :spark at seconds way)`, `(. blasts :shards tone at seconds
		many)`, `(. blasts :blow tone at seconds big)`, `(. blasts :burn at big
		life seconds key)`

	*	`(. blasts :fume at big seconds dt much)`, `(. blasts :burning? key)`

	*	`(. blasts :lights seconds eye) -> lights`

	*	`(. blasts :step seconds dt where under)`, `(. blasts :draws seconds lens
		eye right up pixel sun daylight above) -> draws`

*	**`Fires`**: Fires left burning on what was hit, sparks and their
	embers till they land, all one draw, and their light,
	`lib/gpu/fires.inc`.

	*	`(Fires mesh most) -> fires`

	*	`(. fires :add at extent life seconds key [vel]) -> fires`

	*	`(. fires :step seconds dt where under) -> fires`, `(where key) -> :nil |
		(at rests)` the app's of what one is on, `(under at) -> :nil | (at key)`
		of what one falls on

	*	`(. fires :smoke seconds dt rate) -> pieces`, `(. fires :embers) ->
		pieces`, for a `Particles`

	*	`(. fires :draws seconds lens eye files) -> draws`, `(. fires :lights
		seconds eye bright far) -> lights`

	*	`(. fires :douse at r [spared]) -> fires`

*	**`planet-of`**: Planets of a name, `lib/gpu/planet.inc`: one of nine
	kinds, an Earth, a gas giant, a ringed one, a machine, a desert, lava,
	ice, a bare moon or one of rock, the same of the same name to every app;
	its maps baked the once, by `lib/gpu/shaders/planet_bake.shader`, and
	kept, `cache/planets/`, for `lib/gpu/shaders/planet.shader` to draw it by.

	*	`(planet-of name) -> planet`, `(planet-row kind [picks]) -> planet`,
		`(planet-named name) -> :nil | kind`, `(planet-picks name) -> (pick
		...)`, the eight numbers from 0 to 1 its planet is by, for what else
		there is at it

	*	`(planet-maps name planet [say (w h)]) -> (colour info cloud storms
		facing pixels)`: three canvases, for its `planet_map`, `planet_info` and
		`planet_cloud`; `facing` the longitude of what is to be seen of it.
		4096 by 2048 if not said, 32 MB each; half that each way is enough for
		one that is not looked at closely, or for an app with one a level

	*	`(planet-look-vals planet maps)`, `(planet-ring-vals planet) -> ((name
		val) ...)`: the shaders' inputs that are the planet's own

*	**`stars-view`**: Stars drawn on a canvas, `lib/gpu/star.inc`, faint,
	middling and bright with four spikes, the ones of the sky's map; a view
	of them is the same of the same seed.

	*	`(stars-view canvas w h seed)`, `(star-faint canvas x y stretch k warm)`,
		`(star-middling canvas x y stretch k warm)`, `(star-bright canvas x y
		stretch k warm long spikes)`

## GPU Compute and Triangles

The GPU of a node, through the host's SDL3 GPU table: buffers, kernels,
shader pairs, meshes, pictures and targets. A node with no GPU has a
`(gpu-format)` of `+gpu_code_none`.

*	**`gpu-format`**: The language the GPU takes, `+gpu_code_none` if there
	is no GPU.

	*	`(gpu-format) -> +gpu_code_none | +gpu_code_msl | +gpu_code_spirv`

*	**`gpu-buffer` / `gpu-buffer-free` / `gpu-write` / `gpu-read` /
	`gpu-bytes`**: Buffers on the GPU, written and read back.

	*	`(gpu-buffer size [draws]) -> :nil | buffer`, with draws for a pixel
		shader to read too

	*	`(gpu-write buffer offset str | nums | buf) -> :t | :nil`

	*	`(gpu-read buffer offset len | nums [buf at]) -> :nil | str | nums | buf`

	*	`(gpu-read-ask buffer offset len) -> :nil | ticket` and
		`(gpu-read-had ticket len | nums [buf at])`, the same in two parts:
		asked for behind the work it is the end of, and had later

*	**`gpu-wait` / `gpu-take`**: A ticket of a dispatch or a draw waited
	for, giving way to the node's other tasks, and let go of. Waited for
	on mail, `(gpu-notify)`, or on a host older than 6 asked every 0.5 ms.

	*	`(gpu-wait ticket) -> ticket`

*	**`gpu-notify`**: A mailbox of this node told when what a handle is of
	is over: kind `+gpu_tell_ticket` a ticket, its work, `+gpu_tell_kernel`
	a kernel, built or failed, `+gpu_tell_pair` the
	pair that kept the task's last `(gpu-draw)` from drawing, handle 0. A
	thread of the host waits for the GPU's fence, or the builder says as it
	finishes, and posts, `src/host/events.h`; the kernel mails the task a
	long, which waits on its mail and asks nothing. A
	ticket is not taken till its mail comes. A draw into the GUI's texture
	has its fence kept by the GUI driver, so an empty command buffer is
	given after it and its fence waited for. `(gpu-wait)`,
	`(gpu-dispatch)` and the GPU child's draws wait so: Water on one node,
	every wait told, none asked. `:nil` if it can not be: a host older than
	6, or a draw kept by the GUI's texture and not by a pair, which is
	asked.

	*	`(gpu-notify handle kind mbox) -> :t | :nil`

*	**`gpu-kernel` / `gpu-kernel-free` / `gpu-dispatch` / `gpu-run`**:
	Compute kernels, given to the GPU's one queue or run and waited for.

	*	`(gpu-kernel code (reads writes uniforms tx ty tz)) -> :nil | kernel`

	*	`(gpu-run kernel (buffer ...) uniforms (x y z)) -> :t | :nil`

*	**`gpu-batched` / `gpu-batch`**: A list of kernels given to the GPU as
	one, each run once what was before it is over: a chain of small ones
	is 4 us each so, for 18 given by themselves. A list is such strs one
	after another, and may be given again. `:nil` of a host older than 9.
	`(shader-gpu-batched)` of `lib/gpu/kernel.inc` is one of a shader.

	*	`(gpu-batched kernel (buffer ...) uniforms (x y z)) -> str`

	*	`(gpu-batch str) -> :nil | ticket`

*	**`gpu-pair` / `gpu-mesh` / `gpu-picture` / `gpu-target`**: A pair of
	shaders, a mesh, a picture to read from, and a target to draw into, each
	with a `-free`.

	*	`(gpu-mesh verts) -> :nil | mesh`

	*	`(gpu-picture pixels width height [mips]) -> :nil | picture`

	*	`(gpu-target width height) -> :nil | target`

*	**`gpu-draw-frame` / `gpu-frame-jitter` / `gpu-draw` /
	`gpu-take-pixels`**: A frame of draws made, moved a part of a pixel,
	drawn into a target or the GUI's texture, and its pixels read back. A
	draw of a list of meshes, and one of their instances, is a draw of each.

	*	`(gpu-draw target frame [gui y y1]) -> 0 | :nil | ticket`

	*	`(gpu-take-pixels ticket len [buf at]) -> str | buf`

*	**`gpu-call`**: The native under all of them.

*	**`shader-gpu-kernel` / `shader-gpu-run` / `shader-gpu-run-paced` /
	`shader-gpu-dispatch`**: A shader language kernel made for this GPU and
	run over a range, at once, a piece at a time so the GUI has its turn,
	or not waited for.

	*	`(shader-gpu-kernel program) -> :nil | kernel`

	*	`(shader-gpu-run program kernel block from to (buffer ...)) -> :t | :nil`

*	**`shader-gpu-kernel-tried`**: The kernel for this node's GPU if this
	machine's GPU builds it in a while, else `:nil` and it is run on the
	CPU. The first time a machine meets a kernel one node builds it in a
	process of its own, `lib/gpu/kernel_trial.lisp`, under a lock, killed
	if not done in 60 s, what was found kept in `cache/gpu_ways/` of the
	kernel's code and the kind of GPU, and every node goes by it. A
	build in a node can not be stopped, and the Pi 4's driver took 19
	minutes and all the memory for the reef's field. The fields of
	`lib/mesh/field.inc` and Water's reef are made so.

	A driver's compiler puts a big function in at every place it is called
	from, and the time it takes goes up far faster than how many those are.
	A field asked in five places of a kernel took an x64 MacBook's Radeon
	over 60 s to build and was put down as one it can not; asked in one
	place, in a loop over what is wanted of it, 2 s. So a big function has
	one call in a kernel, or two.

	An app with many kernels has them tried side by side first, a
	`(shader-gpu-try)` of each in a farm of jobs: it is the
	trial alone, and gives what the kernel is built of.

	*	`(shader-gpu-kernel-tried program) -> :nil | kernel`

	*	`(shader-gpu-try program) -> :nil | (text layout)`

*	**`shader-run`**: A kernel run over a range on the GPU of the node if
	it has a kernel for it, a piece at a time sized to a tick of the GUI,
	which shares the GPU, the pace of each kernel kept; else native on the
	CPU a slice at a time, the node's other tasks given a turn between. Its
	buffers Lisp vectors in the program's order, those it writes written
	back. A machine runs its kernels one way: the GPU's floats are its own
	to the last places, and the one GPU gives the one numbers every time,
	so chunks meet. The fields of `lib/mesh/field.inc` and Water's reef,
	whose 48 chunks are 0.8 s on the M4's GPU where the CPU was 4.1.

	*	`(shader-run program native kernel ((name val) ...) from to (vector ...)
		[slice]) -> :t`

*	**`shader-pixel-kernel`**: A pixel shader's file made a kernel over the
	pixels of a tile.

	*	`(shader-pixel-kernel file) -> :nil | program`

*	**`shader-gpu-pair` / `shader-pair-text`**: A vertex and pixel shader as
	a pair this GPU draws triangles with, its made text kept by hash.

	*	`(shader-gpu-pair vertex pixel [cull flat]) -> :nil | pair`, flat, or a
		cull of `:flat`, no depth and one sample a pixel

*	**`gpu-pair-free` / `gpu-mesh-free` / `gpu-picture-free` /
	`gpu-target-free`**: A pipeline pair, mesh, picture or target the GPU
	holds let go of.

Detail: `docs/ai_digest/shader_language.md`.

## Renders and the Render Farm

A frame drawn by a farm of children over the nodes or by a farm of one on
the GPU, the same job and the same answer, held by the app as a render.

*	**`Render-shade`**: A pixel shader over the frame, a frame its inputs.

	*	`(Render-shade canvas file [lines]) -> render`

*	**`Render-tris`**: Meshes drawn by a vertex and a pixel shader, a frame
	a list of draws, each with its own pair and cull if wanted.

	*	`(Render-tris canvas vfile pfile [cull]) -> render`, `:none`, `:front`, or
		`:flat` for a picture that is all a pixel shader's

*	**`Render-work`**: Children of the app's own, what a frame is given by
	properties `:jobs_fn`, `:here_fn`, `:reply_fn` and others.

	*	`(Render-work canvas child [gpu_child]) -> render`

*	**`Render-rows`**: A canvas drawn by this task, or a slice of its rows by each
	node, `lib/gpu/render_rows.inc`.

	*	`(Render-rows canvas child status frame_fn draw_fn what_fn) -> render`

	*	`(. render :next) -> render`, `(. render :nodes on) -> :nil | :t`

	*	`(rows-canvas width height) -> canvas`, `(rows-child width height draw_fn)`

*	**`Render`**: The class they share. `:read` takes the render's mail
	with the app's, `:frame` gives a frame, `:busy` says one is out.

	*	`(. render :read select before) -> (idx msg)`

	*	`(. render :frame draws [passes]) -> :nil | :t`. A draw's mesh is a number,
		`(mesh inst)`, or `(mesh inst run)`, many alike but for those numbers as one
		draw, a `nums` an app may make the once and keep.

	*	`(. render :mode [mode]) -> :gpu | :cpu`

*	**`:tick` / `:canvas` / `:drop` / `:how` / `:stop` / `:close`**: Keeping
	the farm alive, a new canvas, a frame given up, a line of status, and
	letting the farm go.

*	**`:mesh` / `:unmesh` / `:forget` / `:pair` / `:files` / `:size` /
	`:gpu?` / `:here` / `:mail`**: Of `Render-tris`, the meshes told to the
	children once, the pairs read once, and a frame drawn in the app's task.

	*	`(. render :mesh id verts [vfile]) -> render`

*	**`:ready`**: Of `Render-tris`, pairs of shaders built by the GPU before
	anything is drawn with them, so no frame halts for one: some at once,
	`(:busy)` till they are, and those still to be asked for given back.

	*	`(. render :ready ((vfile pfile [cull]) ...)) -> pairs`

*	**`hold-ready` / `hold-culled`**: All the pairs an app draws with, built
	by `(hold-on?)` while its name is up, and those drawn with a cull that is
	not the render's.

	*	`(hold-ready ((vfile pfile [cull]) ...))`

	*	`(hold-culled cull files ...) -> ((vfile pfile cull) ...)`

*	**`shader-tile` / `shader-tile-show`**: The job of a tile of a pixel
	shader, and its pixels put on the canvas when a child could not reach
	them.

	*	`(shader-tile file inputs x y x1 y1 width height shared [target]) -> job`

*	**`shader-strip` / `shader-strip-texture` / `shader-strip-picture` /
	`shader-mesh-send`**: The job of a strip of triangles, the pictures it
	reads named by shared memory key, and a mesh sent to a child that asks.

	*	`(shader-strip vfile pfile ask shared width height y y1 cull draws
		[target fill_argb passes]) -> job`

*	**`shader-picture`**: A picture file for a shader to read, `lib/gpu/tris.inc`,
	its pixels in shared memory if the host has it, so the nodes that draw a
	strip each read the one copy; rescaled to a square of `side` if given.

	*	`(shader-picture file [side]) -> canvas`

*	**`shader-vertex-floats` / `shader-instance-floats` /
	`shader-instance-expand`**: Sizes of a vertex and an instance, and
	instances laid out as vertices.

*	**`+shader_tile_child` / `+shader_shade_child` / `+shader_tris_child` /
	`+shader_tris_gpu_child`**: The library's children, a tile on the CPU and
	on the GPU, triangles on the CPU and on the GPU.

Detail: `docs/ai_digest/render_farm.md`.

## Detail, Sub-frames, Sun and Day

What the 3D demos share on top of a render: a detail ladder fitted to the
frame rate, frames smoothed by sub-frames, the sun's shadow map, a day that
goes round, and stock shapes.

*	**`Detail` / `Details`**: A ladder of rungs of detail, and two of them,
	the CPU's and the GPU's, of which only the side that holds the frames
	back moves. The GPU's steps up only if each second on the way there its
	frames were waited for next to not at all: at 60 a second nothing else
	says if it has room for more.

	*	`(Detail least [rung]) -> detail`

	*	`(Details cpu_least gpu_least [cpu_rung gpu_rung slow_under fast_over])
		-> details`

	*	`(. details :frame cpu gpu) -> details`

	*	`(. details :fit rate) -> :nil | :cpu | :gpu`

*	**`:rung` / `:least` / `:hold` / `:settled?` / `:fails` / `:down` /
	`:up` / `:reach` / `:cpu` / `:gpu`**: A ladder's rung, held still while
	a world is made, and stepped.

*	**`sub-frames-frame` / `sub-frames-mesh`**: A frame drawn by the GPU as
	`n` passes each moved a part of a pixel, and shown as their mean.

	*	`(sub-frames-frame render draws passes n frame mesh [over]) -> :nil | :t`,
		`over`, `(files pvals pictures draws)`, to change the whole picture by a
		pixel shader before it is shown, on the GPU alone

	*	`(sub-frames-mesh render mesh) -> render`

*	**`sub-frames-rung` / `sub-frames-past` / `sub-frames-turns` /
	`sub-frames-status`**: How many sub-frames a rung has, the app's own
	rung under them, their turns, and `, AA n` for a status line.
	`+sub_frames_most` and `+sub_frames_rungs` are the most and the rungs
	they take.

*	**`Shadows` / `shadow-map`**: The shade of the sun or the moon, by maps of
	the world and one of its own for any object said to have one,
	`lib/gpu/shadows.inc`, `docs/ai_digest/render_farm.md`.

	*	`(shadow-map name wide [:key val ...]) -> shadow_map`

	*	`(Shadows maps [most own_texels own_soft own_casts own_each]) -> shadows`

	*	`(shadow-box? lens lo hi) -> :t | :nil`, is any of a box on a map, so
		what is not need not be drawn into it.

*	**`day-state` / `day-clock`**: A day, dusk, night and dawn, so many
	seconds in: the sun, the moon, the haze and sky, the light and how much
	it is night; and the time of day.

	*	`(day-state at) -> (sun_at moon_way sun haze above daylight shine night)`

	*	`sun` is the way the land's light comes from, the sun's till it is down and then the
		moon's, and it is as long as that is strong, 1 all of it and next to none as the one
		gives way to the other. `(dot facing sun)` needs no more; a ray along it, or the
		view of a shadow map, takes `(vec-norm sun)`.

	*	`(day-on seconds)` that, of an app's `day`, put in its vars of those names

	*	`(day-clock at) -> minutes`

*	**`Day`**: Where an app's day is as it goes on, so many times slower
	than its seconds, and the slider that shows it and that a hand moves
	it by.

	*	`(Day slider start slow [total]) -> day`

	*	`(. day :tick seconds) -> at`

	*	`(. day :at) -> at`

	*	`(. day :drag) -> day`

*	**`sky-verts` / `globe-verts` / `tube-verts`**: Stock meshes, two
	triangles over the frame, a ball with map places, and an open tube.

	*	`(globe-verts segs rings) -> floats`

*	**`sheet-bake`**: A sheet made once by a pixel shader and kept as a
	picture, a bump or a paint.

	*	`(sheet-bake file wide high pixel vals [pictures]) -> canvas`

Detail: `docs/ai_digest/render_farm.md`.

## The Window of an App a Render Draws

The picture of such an app is its window: its size, its frames, its name up
while it makes what it draws, the pointer and the keys, and the widgets and
events those apps share, of `lib/gui/` and `lib/gpu/app_view.inc`.

*	**`view-event`**: Esc as the button that runs and holds an app,
	`lib/gui/escape.inc`: the event of that button, once a press, else what the
	message is for.

	*	`(view-event msg event) -> id`

*	**`Turn`**: A turn about x, y and z in three sliders, of
	`lib/gui/turn.inc`, a widget: `(. (ui-element *turn* (Turn)) :connect
	+event_turn)`. It holds the three angles, and a slider moved is its one
	event.

	*	`(. turn :get_turn) -> (x y z)`, `(. turn :set_turn x y z) -> turn`

	*	`(. turn :spin x y z) -> turn`, turned on by so much about each.

*	**`:middle`**: Of a window, the middle of its desktop, `(. window :open
	:middle)` as it opens and `(. window :middle)` as that is sized.

*	**`rgb-argb`**: A colour of three doubles, 0 to 1, made an argb, a part
	past either end held there, of `lib/consts/colors.inc`.

	*	`(rgb-argb (r g b) [a]) -> argb`

*	**`defaction`**: An action of an app whose text view is `*edit*`, a
	method of that and then the app's own `(refresh)`: `(defaction
	:select_all)` is `(action-select-all)`.

*	**`touch-event`**: Fingers for an app whose loop reads the mouse itself,
	`lib/gui/touch.inc`: one finger as the mouse, two as a pinch. A finger is a
	pointer event, `+ev_type_pointer`, and a loop that asks for `+ev_type_mouse`
	hears none of it. `pinched` is called with how much further apart the two
	went, over 1 for further, to zoom by as the wheel does.

	*	`(touch-event msg [pinched]) -> msg`

*	**`app-zoom-set` / `app-frame` / `app-tick` / `app-stick`**: The window of an app a
	render draws, `lib/gpu/app_view.inc`, by the app's own vars: its
	canvas made and shown as its size changes, when a frame is due and the
	next tick, the pointer as a stick, the music's button, and what each
	loop of such an app does alike: the events every one has, the keys held,
	how many frames a second, the clock of what is drawn, held or not.

	*	`(app-canvas size) -> canvas`, `(app-size-set wanted)`, `(app-zoom-set sizes
		at)`, `(app-canvas-new)`, `(app-canvas-show)`

	*	`(app-loop-open tip tick)`, `(app-loop-close)`, `(app-frame-whole?) -> :t |
		:nil`, `(app-frame making going draw) -> :t | :nil`, `(app-frame-due?) -> :t |
		:nil`, `(app-tick going ladder began said [ladder_set]) -> :nil | rate`

	*	`(app-frame-rate waiting) -> :nil | rate`, once a second; `(app-frame-clock
		going) -> (dt seconds)`; `(app-place-keep place saved)`, the settings kept
		as the place changes

	*	`(app-common id sizes) -> :t | :nil`: the size up and down, the GUI
		resized, and the music's three, asked first of an event's id

	*	`(app-key? msg)`, `(app-key-held msg) -> :nil | key`, the key if it is
		one just pressed, `(app-held? key ...)`, by the app's `held`, a list

	*	`(app-on-view? msg type)`, `(app-stick msg) -> (x y)`, `(app-pointer msg)
		-> :nil | (fresh buttons)`, a hand on the picture, where it is and what it
		presses; `(ui-app-day)`, the slider of a `(Day)`; `(app-detail-set)`, the
		sub-frames and the shade of the ladder's rung

	*	`(app-run-show bar on)`, `(app-music-show)`, `(app-music-flip)`,
		`(app-music-status) -> str`

	*	`(hold-open name by sizes at [spot])`, `(hold-spot) -> (x y)`,
		`(hold-say what [doing])`, `(hold-again)`, `(hold-done)`: the window
		opened before what it draws is made, its view saying the app's name and
		who it is by over stars, a second at the
		least, and what is being made; and again, `(hold-again)`, running,
		in place of its last frame, if there is more to make. What is said
		is broken into lines if the window is narrower, at its commas first.
		The size changed while the name is up, `(app-size-set)`, `(app-zoom-set)`,
		has it all drawn again to fit, `(hold-resize)`

	*	`(hold-on? to_make) -> :t | :nil`, `(hold-up?) -> :t | :nil`: for an app
		whose farm makes what it draws, its loop running: asked by its
		`(next-frame)`, the name stays up while `(to_make) -> (what left)`
		has any left, and says which and how many; the shaders the GPU is
		building are said as it builds them

	*	`(hold-events)`: what is done to the window while the app is busy and its
		loop does not run, dragged, sized, closed, the rest left for the app;
		`(hold-say)` does it too. `(hold-show what [doing])`, what `(hold-say)`
		draws, at once

	*	`(hold-chrome name y high edge)`, a name on the canvas in the chrome of
		old titles, its foot at y, and `(hold-fit path text high most) -> font`,
		a font so high, or less if the text would be wider than `most`

Detail: `docs/ai_digest/render_farm.md`.

## SQLite Databases

`lib/sqlite/sqlite.inc`: SQLite files read and written, compatible with
SQLite's own tools both ways. A database is an environment, a row a list of
values in column order: `:nil`, a num, a double, a str for text, `bytes` for
a blob. `docs/lisp/sqlite.md`.

*	**`sql-open` / `sql-close`**: A database, read whole, or new.

	*	`(sql-open path) -> db`

	*	`(sql-close db) -> :t`

*	**`sql-tables` / `sql-schema` / `sql-columns` / `sql-indexes`**: What is
	in it.

	*	`(sql-schema db table) -> ((col type) ...)`

*	**`sql-select` / `sql-rowid`**: Rows, filtered by a function of the row.

	*	`(sql-select db table [:columns (col ...) :where fn :order col :desc
		:t :limit n :offset n]) -> (row ...)`

	*	`(sql-rowid db table rowid) -> :nil | row`

*	**`sql-insert` / `sql-update` / `sql-delete`**: Rows changed, a commit
	each outside a transaction.

	*	`(sql-insert db table row) -> rowid`

	*	`(sql-update db table ((col value) ...) [:where fn :rowids fset])
		-> n`

	*	`(sql-delete db table [:where fn :rowids fset]) -> n`

*	**`sql-create-table` / `sql-drop-table` / `sql-create-index` /
	`sql-drop-index`**: The schema changed.

	*	`(sql-create-table db table (def ...)) -> :t`

	*	`(sql-create-index db table (col ...) [:unique :t :name str]) -> :t`

*	**`sql-tx` / `sql-integrity`**: Changes all or none, and a check.

	*	`(sql-tx db thunk) -> what the thunk gives`

	*	`(sql-integrity db) -> :t | str`

*	**`sql-begin` / `sql-commit` / `sql-rollback`**: A transaction by hand.

*	**`sql-exec` / `sql-query`**: SQL text, a subset, run by the calls
	above, what it does not know refused by name.

	*	`(sql-exec db text [params]) -> result`

	*	`(sql-query db text [params]) -> (row ...)`

## XML and Markup Parsing

*	**`XML-parse`**: Tokenizes an XML/SVG stream and invokes callback handlers
	for tags, attributes, and body text.

	*	`(XML-parse stream fnc_in fnc_out fnc_text)`

*	**`xml-entities`**: A text's entities made their characters.

## Text Buffers, Highlighting, and Regex Search

Multi-cursor text engine, syntax coloring, pattern queries, and regex
substitution.

*	**`Buffer` / `Document`**: Multi-cursor document buffer models.

*	**`Syntax`**: Tokenizes source text and maps tokens to syntax highlight
	styles.

*	**`Dictionary`**: Prefix-indexed dictionary with auto-complete support.

*	**`Regexp`**: The text search engine, plain text and regular expressions.

*	**`found?` / `match?` / `matches` / `substr`**: Pattern searching.

	*	`(found? text substr) -> :t | :nil`

	*	`(match? text regexp) -> :t | :nil`

	*	`(matches text regexp) -> matches`

	*	`(substr text substr) -> matches`

*	**`matches-lines`**: The matches of each of a list of lines, as `matches`
	gives them, every line in one call.

	*	`(matches-lines lines regexp) -> (matches ...)`

*	**`query`**: A pattern made ready for `match?`, `matches` and
	`matches-lines`, the first of the two it gives: a regexp compiled, whole
	words or plain text.

	*	`(query pattern whole_words regexp ignore_case [lines]) -> (meta pattern)`

*	**`lines-matching`**: Where each line of a text of many is that a pattern
	matches, the text searched as one: a `query` given `lines`.

	*	`(lines-matching text meta) -> (start end ...)`

*	**`read-lines`**: The next whole lines of a stream, some `size` bytes.

	*	`(read-lines stream size) -> :nil | text`

*	**`replace-compile`**: Compiles a substitution string supporting `$1`
	capture group references.

	*	`(replace-compile rep_str) -> compiled`

*	**`replace-matches` / `replace-regex` / `replace-str`**: Executes text
	replacement. Each takes the substitution compiled, or as its str.

	*	`(replace-matches text match_lst compiled) -> text`

	*	`(replace-regex text pattern compiled) -> text`

	*	`(replace-str text pattern compiled) -> text`

*	**`replace-edits` / `replace-str-edits`**: Generates
	`(start end rep_str)` edit operations for document buffers.

	*	`(replace-edits text match_lst compiled) -> ((start end rep_str) ...)`

*	**`regexp-native`**: A compiled pattern's own native code, for much text,
	`lib/text/regexp_make.inc`.

	*	`(regexp-native meta) -> meta`

*	**`escape-regexp`**: Escapes regex metacharacters in a literal string.

	*	`(escape-regexp str) -> str`

*	**`char-class`**: Builds and interns a sorted binary-searchable character
	class.

	*	`(char-class key) -> str`

*	**`str-only`**: Each char of a str that is not of a class made a `_`, to
	be a file's name.

	*	`(str-only str char_class) -> str`

*	**`Agent`** and **`model-turn` / `model-sessions` / `model-talk` / `model-drop`**:
	A language model asked, by the service `@Model`, `service/model/app.inc`, and one
	with the commands that read for its hands, `lib/agent/agent.inc`.
	`docs/apps/agent.md`.

	*	`(Agent url model told [session]) -> agent`

	*	`(model-turn request told) -> answer`

*	**`Completer`**: What a Tab does to a line being typed: a path, a word of a
	`Dictionary`, or the nearest to one misspelt. `(. dictionary :extend prefix)`
	and `(. dictionary :spell word)` are under it, `(:count_words stream)` has the
	commonest come first. `lib/text/completer.inc`.

	*	`(. completer :tab text cursor) -> (text cursor choices at)`

*	**`utf8-cells`**: A line of text for a `Vdu`, a cell a character, `lib/text/utf8.inc`.
	A string is UTF-8, its length and its places bytes; plain ASCII is given back
	as it is.

	*	`(utf8-cells str) -> str | nums`

*	**`utf8-size` / `utf8-place`**: How many bytes the character at a place is, 0
	if none starts there, and where so many characters on is.

	*	`(utf8-size str i n) -> 0 | bytes`

	*	`(utf8-place str n [i]) -> i`

*	**`csr-sort` / `csr-floor` / `csr-sort-top` / `csr-sort-bot` /
	`csr-within`**: Multi-cursor geometric helpers.

*	**`edit-find` / `edit-replace` / `edit-insert` / `edit-get-text` /
	`edit-cursors` / `edit-print`** and the other `edit-` commands of
	`lib/text/edit.inc`: A document edited by a script, as the `edit` command
	does. Each works on the `Document` bound to `*edit*`, of the file
	`*file*`: finds, a cursor put on each thing found, the text of the
	cursors had, replaced, moved, cut, pasted, sorted. `edit-split-text` and
	`edit-join-text` make lines of a text and back.

	*	`(edit-find pattern [:w :x :i])`, whole words, a regexp, case ignored

	*	`(edit-replace pattern)`, what was last found, in the text of each
		cursor

	*	`(edit-get-text) -> str`

*	**`base64-encode` / `base64-decode`**: Bytes as base64 and back.

	*	`(base64-encode data) -> str`

	*	`(base64-decode text) -> :nil | str`

*	**`tree-read` / `tree-form?` / `tree-said` / `tree-text`**: Lisp source
	read as a tree of its forms, comments and all, for the tools that
	check and lay it out.

	*	`(tree-read stream [end heads]) -> (nodes open stray)`

*	**`format-lisp`**: Lisp source laid out as `fmt` has it.

	*	`(format-lisp data [limit]) -> str`

*	**`tokenize-line` / `undoable` / `blank-line?`**: A line's tokens, for
	the editor's colours, an edit that can be undone, and a blank line.

Words laid out as lines of a width, `reflow`, is in every task, and told in
`docs/ai_digest/lisp_primitives.md`.

Detail: `docs/lisp/searching.md`, `docs/lisp/charclass.md`.

## Whiteboard Documents and Boards

`lib/cwb/`: the `.cwb` document of shapes and groups in layers, a board that
works on it by pointers with undo, its menus and instruments, sharing, and
diagrams made by a program. Nothing of it needs a screen.

*	**`cwb-doc` / `cwb-shape` / `cwb-text` / `cwb-group` / `cwb-add`**: A
	document, and its items: a shape is an SVG path with a fill, a stroke and
	a place.

	*	`(cwb-doc [width height]) -> doc`

	*	`(cwb-shape d [key val] ...) -> shape`

	*	`(cwb-text text x y [key val] ...) -> shape`

	*	`(cwb-group items [key val] ...) -> group`

	*	`(cwb-add doc item [index]) -> item`

*	**`cwb-find` / `cwb-remove` / `cwb-remove-ids` / `cwb-each` /
	`cwb-items` / `cwb-layer` / `cwb-layers` / `cwb-new-id` / `cwb-adopt` /
	`cwb-get` / `cwb-set` / `cwb-item` / `cwb-items!` / `cwb-slot` /
	`cwb-shape?` / `cwb-group?` / `cwb-text-mid`**: Items by id, and their
	fields.

	*	`(cwb-find doc id) -> :nil | (item layer_index holder)`

*	**`cwb-d` / `cwb-d-line` / `cwb-d-points` / `cwb-d-paths` /
	`cwb-d-dashes` / `cwb-d-rect` / `cwb-d-ellipse` / `cwb-d-arc` /
	`cwb-num`**: The d of a shape made.

	*	`(cwb-d-rect x y x1 y1 [r]) -> d`

*	**`cwb-place` / `cwb-place!` / `cwb-place-mat` / `cwb-mat-place` /
	`cwb-inv` / `cwb-mat-paths` / `cwb-unslant` / `place-move` /
	`place-turn` / `place-angle` / `place-scale` / `place-pair` /
	`place-by-mat` / `scatter-place`**: Where an item is, moved, turned and
	sized.

*	**`cwb-save` / `cwb-load`**: The file, as text; `cwb-out` `cwb-in`
	`cwb-item-out` `cwb-item-in` the tree of it.

	*	`(cwb-save doc stream) -> stream`

	*	`(cwb-load stream) -> :nil | doc`

*	**`cwb-draw` / `cwb-draw-items` / `cwb-paper`**: A document drawn, and
	the paper behind it.

	*	`(cwb-draw canvas doc [m clip skip]) -> count`

	*	`(cwb-paper canvas width height back style gap [y y1]) -> canvas`

*	**`cwb-outline` / `cwb-flat` / `cwb-box` / `cwb-box-forget` /
	`cwb-bounds` / `cwb-doc-bounds` / `cwb-fit` / `cwb-walk`**: Outlines,
	polygons and boxes of items.

*	**`cwb-hit` / `cwb-shape-hit?` / `cwb-shape-touch?` / `cwb-touch-box` /
	`cwb-in-box` / `cwb-rub` / `cwb-rub?` / `cwb-rub-points` / `cwb-id-set` /
	`cwb-id?` / `cwb-pick`**: What is at a point or in a box, and rubbing
	out.

	*	`(cwb-hit doc x y [tol m]) -> :nil | (item layer_index shape)`

*	**`Board`**: A document worked on: pointers, bindings, selection, undo,
	and every change a hand can make as a method.

	*	`(Board [doc]) -> board`

	*	`(. board :pointers events) -> board`

	*	`(. board :undo) -> :t | :nil`

	*	`(. board :draw canvas [m clip]) -> count`

*	**`Board` methods**: selection `:select` `:select_all` `:toggle_select`
	`:selected_items` `:pick_up`; changes `:add` `:remove` `:delete` `:group`
	`:ungroup` `:order` `:align` `:duplicate` `:insert` `:transform` `:style`
	`:paint` `:rub` `:bite` `:crop` `:fit` `:new` `:resize` `:clear` `:redo`;
	drawing `:draw_overlay` `:draw_selected` `:draw_actors`; with its actors
	`Surface`, `Things` and `Handles`, and the `board-...` helpers.

*	**`board-pen-d` / `board-none?`**: The path of a line drawn by hand, curved
	between its points, `x y x y ...`; and if an ink is wholly see through,
	which is none.

	*	`(board-pen-d points) -> d`

	*	`(board-none? ink) -> :t | :nil`

*	**`ptr-event` / `Bindings` / `bindings-default` / `Actor` / `Stage`**:
	Pointers, `lib/cwb/pointer.inc`, the rules that say what each is, and a
	stage that hands them to its actors; `ptr-...` helpers.

	*	`(ptr-event id kind buttons x y [pressure time]) -> event`

*	**`ptr-main` / `ptr-device` / `ptr-at`**: An event as its main role, by
	which a device's pen and width are read; the device of a pointer's id;
	and where the value of a key is in what a rule binds.

	*	`(ptr-main event) -> event`

	*	`(ptr-device id) -> device`

	*	`(ptr-at what key) -> :nil | index`

*	**`Panel` / `Palette` / `Swatches`**: Menus on the board; `palette-open`
	`palette-float` `palette-enable` `palettes` `swatches-on` `swatch-colors`
	`swatch-tip` `pal-tip` `pal-icon` `pal-ink-cell` `pal-line` `cell-rows`.

*	**`Instrument` / `Ruler` / `Protractor` / `Circle` / `Setsquare` /
	`Setsquare45`**: Instruments whose edges hold a pen, `lib/cwb/tools.inc`;
	`tool-...` helpers.

*	**`share-start` / `share-stop` / `share-add` / `share-drop` /
	`share-delta` / `share-apply` / `share-acked`**: A board shared with
	others by deltas of text, sent by the app; `share-note` `share-ids`
	`share-tops` `share-temps` `share-pointers` `share-held-for`
	`share-self-holds` `share-id-base`.

	*	`(share-delta board key) -> :nil | text`

	*	`(share-apply board text from) -> :t | :nil`

*	**`Stripes`**: A board drawn in stripes by a child on each node,
	`lib/cwb/stripes.inc`; `stripes-delta` `stripes-apply` `stripes-full?`.

	*	`(Stripes board [herd]) -> stripes`

	*	`(. stripes :frame canvas zoom style [m]) -> :t | :nil`

*	**`dia-...` / `diagram` / `diagram-save`**: Diagrams laid out by a
	program as documents, `lib/cwb/diagram.inc`: boxes, cards, arrows, trees
	and class hierarchies.

	*	`(dia-box text w h [fill size bold]) -> (group width height)`

	*	`(dia-scene) -> scene`

	*	`(dia-put scene name part x y) -> scene`

	*	`(dia-shape scene d [key val] ...) -> scene`

	*	`(dia-join scene from to [label heads bend]) -> scene`

	*	`(dia-scene-doc scene [pad]) -> doc`

	*	`(diagram-save doc file)`

*	**`dia-pill` / `dia-card` / `dia-row` / `dia-tree`**: The parts of a
	diagram, each `(group width height)` as `dia-box` gives: words in a round
	box, a card of a title and sections of rows, pills in lines, and a tree
	of `(name parent)` nodes.

	*	`(dia-pill text [size bold fill]) -> (group width height)`

	*	`(dia-card title under sections [fill]) -> (group width height)`

	*	`(dia-row pills gap max_width) -> (group width height)`

	*	`(dia-tree nodes [here]) -> (group width height)`

*	**`dia-words` / `dia-arrow` / `dia-elbow` / `dia-under` /
	`dia-shape-under` / `dia-say`**: Words, an arrow and an elbow line as
	shapes of their own; and put on a scene, a part or a shape under
	everything, the lines too, and words.

	*	`(dia-words text x y size [bold color]) -> shape`

	*	`(dia-arrow x y x1 y1 [heads]) -> group`

	*	`(dia-under scene part x y) -> scene`

	*	`(dia-say scene text x y [size bold color]) -> scene`

*	**`dia-doc` / `dia-hierarchy` / `dia-class`**: A document of parts, as big
	as they are, of a tree of nodes, and of a class: what it comes of, its
	card, and the classes that come of it.

	*	`(dia-doc parts [pad]) -> doc`

	*	`(dia-hierarchy nodes [alone]) -> doc`

	*	`(dia-class name under chain kids sections) -> doc`

Detail: `docs/ai_digest/whiteboard.md`.

## Keyboard Maps

The maps of host scan codes to characters, one file per keyboard in
`lib/gui/`: `keys_macbook_uk.inc`, `keys_macbook_us.inc`,
`keys_microsoft_uk.inc` and `keys_microsoft_us.inc`, the one used named by
`:keyboard_map` in `usr/env.inc`.

*	**`*normal_map*` / `*shift_map*`**: Fmaps of a `+sc_` scan code to its
	character code, without and with shift.

## Task Pools, Pipelines, and Distributed Computing

Load balancing, parallel task execution, and child process pipelines.

*	**`task-away` / `away-value`**: One thing done by a task of its own, and
	what it came to mailed back, `lib/task/away.inc`: a page from the web for
	a window, which goes on being drawn while it comes. The form is evaluated
	with `file` imported for it, and `away-value` reads the mail, `:nil` if
	the form threw.

	*	`(task-away file form mbox)`

	*	`(away-value msg) -> value`

*	**`Pipe`**: Spawns and manages an inter-task pipeline.

*	**`pipe-run`**: Executes a command pipeline and streams standard output to a
	callback.

	*	`(pipe-run cmdline [outfun])`

*	**`pipe-split`**: Parses a command line string into pipeline stages.

	*	`(pipe-split cmdline) -> ((mode cmd) ...)`

*	**`pipe-farm`**: Distributes job execution across a cluster of child
	workers.

	*	`(pipe-farm jobs [retry_timeout told]) -> ((job result) ...)`

*	**`farm-files` / `farm-parts` / `files-search`**: The files of a command
	done in batches, by a farm of the command itself or here, the batches they
	are dealt out in, and those that have a line that matches, by `grep`.

	*	`(farm-files cmd files size here [took least patience]) -> num`

	*	`(farm-parts files size [least]) -> (files ...)`

	*	`(files-search pattern whole_words regexp ignore_case files [opts]) ->
		files`

*	**`Farm` / `Global` / `Local`**: Distributed worker pool managers.

	*	`(Global task task_mbox reply_mbox [create destroy]) -> global`, a child
		on every node, started, asked and heard by it.

*	**`child-loop` / `node-child`**: The loop every child is in, of
	`lib/task/child.inc`, and that of a child of a `Global`.

	*	`(child-loop timeout fn) -> :t | :nil`

	*	`(node-child size fn)`

*	**`job-child`**: The loop of a child of a farm of `Jobs`: each job that
	comes is given to `fn`, `(fn msg mbox)`. Going of its own accord, nothing
	come for `timeout`, it tells its farm, so a job sent to it as it went is
	not lost.

	*	`(job-child timeout fn)`

*	**`Jobs` / `Monitored`, `jobs-farm` / `jobs-end`**: A farm of children,
	the app's jobs given out and answered, one whose jobs say how they go
	as they go, and a farm of jobs run to its end.

	*	`(Jobs path task_mbox reply_mbox [size away]) -> jobs`

	*	`(Monitored path task_mbox reply_mbox told [size away]) -> jobs`

	*	`(jobs-farm path units size retry_timeout on_reply [on_tries told
		away]) -> tries`

	*	`(jobs-end jobs select task_idx reply_idx) -> :nil`, for a farm an app
		keeps: its children told to go, its two mailboxes made new.

*	**`Keepers` / `keeper-child`**: A few children that each keep what they are
	given, asked all at once many times a second, `lib/task/keepers.inc`. None
	on a machine of one node, and the app then does the work itself.

	*	`(Keepers path many) -> keepers`

	*	`(. keepers :up) -> (key ...)`

	*	`(. keepers :ask keys bodies) -> keepers`

	*	`(. keepers :take patience) -> (:nil | str ...)`

	*	`(keeper-child timeout fn_work)`

	*	`(blobs-pack blobs [had to_str]) -> str`, `(blobs-unpack data at had) ->
		num`, what is still the same not sent again.

*	**`off-desktops` / `desktop?`**: The nodes of a machine that hold no
	desktop, for a farm that keeps off them, and if one node shows one.

	*	`(off-desktops nodes) -> nodes`, all of them if every one does

	*	`(desktop? node) -> :t | :nil`, of `sys/lisp.inc`

## Watched Runs

`lib/task/watch.inc`: a run with no window, a training or a race, says what
it does as it goes, to any that watch it, on any machine of the mesh. What it
says is trees, a list headed by a keyword each, and one that comes late is
told all that was said before. The Telemetry app is one that watches.

*	**`watch-open` / `watch-mine` / `watch-alone` / `watch-close`**: A run
	declared, named as given; named by what it is and whose; one of which
	there is to be one at a time, `:nil` if one of its name is going; and no
	longer declared.

	*	`(watch-open name) -> watch`

	*	`(watch-mine what) -> watch`

	*	`(watch-alone name) -> :nil | watch`

	*	`(watch-close watch)`

*	**`watch-say` / `watch-poll` / `watch-asked`**: A thing said to each that
	watches, and kept; those that have come to watch since told all, for a run
	that is quiet a while; and what the run has been asked since.

	*	`(watch-say watch thing) -> watch`

	*	`(watch-poll watch) -> watch`

	*	`(watch-asked watch) -> (thing ...)`

*	**`watch-trim` / `watch-forget`**: A training's history cut to its last
	steps, measures and moves; and the things kept of some kinds let go of.

	*	`(watch-trim history) -> history`

	*	`(watch-forget watch kinds) -> watch`

*	**`watch-runs` / `watch-join` / `watch-leave`**: The runs there are to
	watch; one told to say all it says to a mailbox, sent again every
	`+watch_renew` to go on; and told to say no more to it.

	*	`(watch-runs) -> ((name mbox) ...)`

	*	`(watch-join run mbox)`, `(watch-leave run mbox)`

*	**`watch-reader` / `watch-read` / `watch-stalled?`**: What comes to that
	mailbox read in the order it was said, `bundle` `:t` if it was all said
	before; and if that never came, when one that watches joins again with a
	fresh mailbox and reader.

	*	`(watch-reader) -> reader`

	*	`(watch-read reader msg) -> (bundle things)`

	*	`(watch-stalled? reader) -> :t | :nil`

*	**`watch-ask` / `watch-start` / `watch-stop`**: A run asked a thing, a
	tree, which it hears when it will; the run of a task started on a node of
	this machine with no desktop, unless one of its name is going; and every
	run of a name asked to stop.

	*	`(watch-ask run thing)`

	*	`(watch-start task name) -> :t | :nil`

	*	`(watch-stop name)`

Detail: `docs/lisp/watch.md`.

## Rack: One Command on Every Machine

`lib/task/rack.inc`: every machine that takes a sync made the same as this one,
then the command run on each, and on this one, in a new session sized to
itself.

*	**`rack-run`**: Syncs and runs a command line on the machines of the
	mesh, giving the lines SYNC, GONE, SKIP, RAN and DONE.

	*	`(rack-run cmdline [make_first leave_out gone user tree gui all skip
		only said emu node_count]) -> (line ...)`

*	**`rack-fresh`**: A new session on this machine for each phase of
	command lines, and what they said.

	*	`(rack-fresh phases [user gui asker emu node_count]) -> str`

*	**`rack-said` / `rack-session-clear`**: What a session said, as lines
	each with its machine; the nodes and notes a session left cleared.

	*	`(rack-said machine text) -> str`

*	**`rack_member.lisp` / `rack_session.lisp` / `rack_watch.lisp`**: The
	node that stays up as the machine's place in the mesh and runs jobs left
	from a shell, the session of a run, and the watch that stops a session
	whose asker has gone.

Detail: `docs/ai_digest/rack.md`.

## Neural Networks

Networks made from a description of their layers, trained on the CPU or the
GPU, by gradient or by reinforcement (`lib/nn/`).

*	**`nn-model`**: A model of a description, `:dense`, `:conv` and `:pool`
	layers after an `:input`, of doubles or floats.

	*	`(nn-model description [kind]) -> model`

*	**`nn-init` / `nn-net` / `nn-zeros` / `nn-flat` / `nn-clear` /
	`nn-scratch`**: Params made at random, the net of layers over them, its
	gradients, and the vectors a pass works in.

	*	`(nn-init model) -> params`

	*	`(nn-net model params) -> ((rows biases) ...)`

	*	`(nn-scratch model) -> (acts deltas works)`

*	**`nn-forward` / `nn-guess`**: A pass forward, and the output it takes
	the input for.

	*	`(nn-forward model net x scratch) -> outputs`

	*	`(nn-guess outputs) -> index`

*	**`nn-backward` / `nn-backward-error` / `nn-back` / `nn-loss` /
	`nn-loss-mse`**: The gradients of a sample, from a target or from an
	error at the outputs, and the loss.

	*	`(nn-backward model net grads x scratch target) -> loss`

	*	`(nn-backward-error model net grads x scratch e) -> grads`

*	**`nn-save` / `nn-load`**: A model and its params to a stream and back.

	*	`(nn-save model params stream) -> stream`

	*	`(nn-load stream) -> :nil | (model params)`

*	**`nn-kind` / `nn-loss-kind` / `nn-description` / `nn-layers` /
	`nn-params` / `nn-ins` / `nn-outs` / `nn-vector` / `nn-num` /
	`nn-bytes-of` / `nn-layer-sizes` / `nn-fan-in` / `nn-act-of` /
	`nn-option` / `nn-consts` / `nn-activate` / `nn-slope`**: What a model
	is, and vectors and numbers of its kind.

*	**`nn-gemm` / `nn-im2col` / `nn-col2im` / `nn-pool` / `nn-pool-back` /
	`nn-act` / `nn-act-slope` / `nn-scale-bytes`**: The natives of conv and
	pool layers and activations, `lib/nn/lisp.vp`.

	*	`(nn-gemm c a b m n k flags [bias]) -> c`

*	**`adam-make` / `adam-step`**: The Adam optimiser.

	*	`(adam-make params) -> state`

	*	`(adam-step params grads state rate) -> params`

*	**`nn-gpu` / `nn-gpu-data` / `nn-gpu-params` / `nn-gpu-step` /
	`nn-gpu-forward` / `nn-gpu-read` / `nn-gpu-free`**: A model trained on
	the GPU, its params and data set kept there, a step a chain of
	kernels; `nn-gpu-fits?`, `nn-gpu-programs`, `nn-gpu-act`,
	`nn-gpu-shape`, `nn-gpu-go`, `nn-gpu-forward-chain` and
	`nn-gpu-answers` its parts.

	*	`(nn-gpu model capacity) -> :nil | gpu`

	*	`(nn-gpu-step gpu idx inputs labels rate) -> (loss guesses labels)`

	*	`(nn-gpu-read gpu) -> params`

*	**`rl-agent` / `rl-act` / `rl-best` / `rl-keep` / `rl-end` /
	`rl-learn`**: Reinforcement learning, actor and critic in one, learnt
	by PPO; `rl-heads-size`, `rl-spreads-size`, `rl-uniform`, `rl-normal`,
	`rl-noise-fresh`, `rl-chances`, `rl-advantages` and `rl-sample-error`
	its parts.

	*	`(rl-agent model params heads seed [spreads keep rate]) -> agent`

	*	`(rl-act agent obs) -> (action logp value)`

	*	`(rl-best agent obs) -> action`

	*	`(rl-keep agent obs acted earned) -> agent`

	*	`(rl-end agent value) -> agent`

	*	`(rl-learn agent) -> (loss acts)`

*	**`rl-gpu` / `rl-gpu-act` / `rl-gpu-learn` / `rl-gpu-read` /
	`rl-gpu-params` / `rl-gpu-free`**: The same of thousands of actors at
	once, on the GPU, what they are the app's own kernels; `rl-gpu-buf`,
	`rl-gpu-seen`, `rl-gpu-done`, `rl-gpu-paid`, `rl-gpu-row` and
	`rl-gpu-wait` what those kernels are given.

	*	`(rl-gpu model params actors run batch [spreads]) -> :nil | rlg`

	*	`(rl-gpu-act rlg step seed [best]) -> (ticket ...)`

	*	`(rl-gpu-learn rlg seed rate [passes gamma lambda entropy]) ->
		(loss moved earned value)`

*	**`nn-reshape` / `nn-widen` / `nn-narrow` / `nn-deepen` / `nn-shallow` /
	`nn-more-ins` / `nn-dense-layers` / `nn-dense-net`**: A network of dense
	layers changed in shape, what it has learnt kept, as Net2Net.

	*	`(nn-reshape model params seed limits) -> (description params)`

*	**`nn-view` / `nn-view-show` / `nn-view-links` / `nn-view-weights` /
	`nn-view-draw`**: A picture of a network as it runs, of `lib/motion`;
	`nn-view-rect`, `nn-view-figure`, `nn-view-words`, `nn-view-width`,
	`nn-view-unit` and `nn-view-column` its parts.

	*	`(nn-view model width height [opts]) -> view`

	*	`(nn-view-show view acts label) -> view`

	*	`(nn-view-draw view canvas dt pixels) -> :t | :nil`

Detail: `docs/lisp/nn.md`, `docs/ai_digest/neural_networks.md`.

## Language Models

A large language model run on this machine's GPU, from the files it was given
out in, by kernels of the shader language (`lib/language/`). One make of
model, 36 GB.

*	**`Talk`**: One that is talked with, `lib/language/talk.inc`. What it
	has heard it does not hear again.

	*	`(Talk folder [kept drafter]) -> talk`

	*	`(. talk :load [(said layer layers)]) -> talk`

	*	`(. talk :ask body told) -> talk`, `(told event)` as a server of
		one would send it, `:stop` to leave off

	*	`(. talk :close)`

*	**`Words`**: Text as tokens and back, `lib/language/words.inc`.

	*	`(. words :ids str) -> (num ...)`, `(. words :text (num ...)) -> str`

*	**`Language`**: The model itself, `lib/language/model.inc`: `(:hear
	ids)` tokens taken, `(:likely)` what would be next. With a drafter,
	`(:guess id num)` what may come after one, and `(:only ids)` those of
	them that were right.

*	**`weights-open` / `weights-laid` / `weights-load`**: The tensors of
	`.safetensors` files, put in a buffer of the GPU,
	`lib/language/weights.inc`.

*	**`talker-ask` / `talker-state`**: The service that holds one for all
	of the system, `service/talker/app.inc`.

Detail: `docs/ai_digest/language_model.md`.

## Streams, Compression, and Archival Formats

Diffing, patch application, and compression codecs.

*	**`stream-diff`**: Generates a standard diff between two input streams.

	*	`(stream-diff a b c)`

*	**`stream-patch`**: Applies a diff to an input stream, writing the patched
	result.

	*	`(stream-patch a b c)`

*	**`huffman-compress` / `huffman-decompress`**: Adaptive Huffman coding.

	*	`(huffman-compress in_stream out_stream [token_bits block])`

	*	`(huffman-decompress in_stream out_stream) -> :t | :nil`

*	**`huffman-compress-static` / `huffman-decompress-static`**: Static Huffman
	coding.

*	**`rle-compress` / `rle-decompress`**: Run-Length Encoding codec.

	*	`(rle-compress in_stream out_stream [token_bits run_bits])`

	*	`(rle-decompress in_stream out_stream [token_bits run_bits max_tokens])`

*	**`lz4-compress` / `lz4-decompress`**: LZ4 Framed stream compression and
	decompression, `:nil` if what is read is not a frame it knows, what was
	got by then written.

	*	`(lz4-compress in_stream out_stream [window_size])`

	*	`(lz4-decompress in_stream out_stream [window_size]) -> :t | :nil`

*	**`lz4-encode` / `lz4-decode`**: LZ4's native block encoder and decoder,
	over a ring buffer.

	*	`(lz4-encode ring_buf pos chunk hash_table) -> (comp pos)`

	*	`(lz4-decode ring_buf pos comp_chunk) -> pos`

*	**`deflate-compress` / `inflate-decompress` / `inflate-gzip`,
	`*deflate_fixed*`**: Deflate, zlib and gzip streams packed and
	unpacked, and deflate's fixed codes.

	*	`(deflate-compress in_stream out_stream [zlib]) -> :t`

	*	`(inflate-decompress in_stream out_stream [zlib]) -> :nil | :t`

	*	`(inflate-gzip in_stream out_stream) -> :nil | :t`

*	**`huffman-lengths` / `huffman-codes` / `huffman-table` / `huffman-symbol`
	/ `huffman-freqs` / `huffman-book` / `huffman-write-book` /
	`huffman-read-book`**: Huffman codes of a count of each symbol, and a
	book of them written and read.

*	**`hex-encode-stream` / `hex-decode-stream`**: A stream as hex and back.

*	**`write-nums` / `read-nums` / `ints-str`**: An array of numbers written to
	a stream as its bytes, and so many bytes read onto the end of one, of the
	array's kind, `:nil` at the stream's end, `lib/streams/nums.inc`; and
	whole numbers as the 4 byte ints of a buffer or a message.

	*	`(write-nums stream nums) -> byte_count`

	*	`(read-nums stream byte_count nums) -> :nil | nums`

	*	`(ints-str (num ...)) -> str`

*	**`stage` / `stage-mbox`, `stages-load` / `stages-save` /
	`stages-write` / `stages-run`**: A pipeline of stage tasks,
	`lib/streams/stages.inc`, a stream to a stream each: a picture loaded or
	saved through them, a stream written to them, or a pipeline whose two ends
	are stages too, that runs by itself.

	*	`(stage imports fn [arg ...]) -> stage`

	*	`(stages-load stream pixmap type stages) -> :t | :nil`

	*	`(stages-save pixmap type stream stages) -> :t`

	*	`(stages-write stream stages) -> :nil | (out done)`

	*	`(stages-run stages [done]) -> stages`, `done` a mailbox sent `:t`
		when the last has finished

## Hashes, Ciphers, and Random Bytes

The hash and cipher primitives of `lib/crypto/`, the work on each block native
code, the padding and what is done once in Lisp. Keys, nonces, data and
results are all strs of bytes.

*	**`sha256` / `hmac-sha256`**: SHA-256 of a str, 32 bytes, and HMAC
	SHA-256 of a str with a key.

	*	`(sha256 data) -> str`

	*	`(hmac-sha256 key data) -> str`

*	**`hmac-sha256-start`**: The states of the two hashes of an HMAC with the
	key gone in, for many of the one key.

	*	`(hmac-sha256-start key) -> (inner outer)`

*	**`sha256-start` / `sha256-add` / `sha256-end`**: SHA-256 of data that
	comes a part at a time.

	*	`(sha256-start) -> ctx`

	*	`(sha256-add ctx data) -> ctx`

	*	`(sha256-end ctx) -> str`

*	**`sha512` / `sha384`**: SHA-512, 64 bytes, and SHA-384, 48 bytes, with
	`sha512-start` / `sha512-add` / `sha512-end` and `sha384-start` /
	`sha384-end` for data a part at a time.

	*	`(sha512 data) -> str`

	*	`(sha384 data) -> str`

*	**`hkdf-extract` / `hkdf-expand`**: Keys made from a secret, HKDF with
	SHA-256.

	*	`(hkdf-extract salt secret) -> str`

	*	`(hkdf-expand prk info len) -> str`

*	**`pbkdf2-sha256`**: A key from a password, PBKDF2 with HMAC SHA-256,
	made slow by its count; `pbkdf2-bytes` is its helper.

	*	`(pbkdf2-sha256 password salt count size) -> str`

*	**`aead-seal` / `aead-open`**: ChaCha20 with Poly1305, RFC 8439: data
	hidden and guarded, a 32 byte key and a 12 byte nonce; `aead-tag`,
	`aead-open-lisp` and the natives `aead-seal-native` / `aead-open-native`
	with no aad.

	*	`(aead-seal key nonce aad data) -> str`

	*	`(aead-open key nonce aad sealed) -> :nil | str`

*	**`chacha20`**: The ChaCha20 stream cipher alone, which hides but does not
	guard; `chacha20-xor` is the native.

	*	`(chacha20 key nonce counter data) -> str`

*	**`poly1305`**: The Poly1305 tag of a str, with `poly1305-start` /
	`poly1305-add` / `poly1305-end` for data a part at a time, and the native
	`poly1305-blocks`.

	*	`(poly1305 key data) -> str`

*	**`gcm-key` / `gcm-seal` / `gcm-open`**: AES-GCM sealing as TLS 1.2 uses
	it, a key of 16 or 32 bytes.

	*	`(gcm-key key) -> (keys h)`

	*	`(gcm-seal gkey nonce aad data) -> str`

	*	`(gcm-open gkey nonce aad sealed) -> :nil | str`

*	**`aes-key` / `aes-block` / `aes-ctr` / `aes-count`**: AES-128 and
	AES-256 forward only: round keys, one block, counter mode, a counter
	stepped on.

	*	`(aes-key key) -> keys`

	*	`(aes-ctr keys counter data) -> str`

*	**`random-bytes`**: Bytes that can not be guessed, from the host's own
	source, for keys and nonces.

	*	`(random-bytes size) -> str`

*	**`crypto-same?`**: Two strs compared in the same time whatever they
	hold, for checking a tag or a proof.

	*	`(crypto-same? a b) -> :nil | :t`

*	**`crypto-xor`**: Two strs as long as each other, a byte at a time.

	*	`(crypto-xor a b) -> str`

*	**`sha256-blocks` / `sha512-blocks` / `ghash-blocks` / `aes-ctr-xor`**:
	The natives of `lib/crypto/lisp.vp` under the calls above, with `ed-mul`
	for Ed25519.

Detail: `docs/ai_digest/crypto.md`.

## Signatures, Key Exchange, and Certificates

Signing, checking signatures, agreeing a shared secret, and reading and
checking X.509 certificates, as TLS and the storage service need them.

*	**`ed25519-public` / `ed25519-sign` / `ed25519-verify`**: Ed25519
	signatures, RFC 8032, from a secret seed of 32 bytes; the field and point
	helpers are the `ed-` functions (`ed-mul`, `ed-add`, `ed-scalarmult`,
	`ed-pack`, `ed-unpack`, `ed-encode`, `ed-inv` and others).

	*	`(ed25519-public seed) -> str`

	*	`(ed25519-sign seed message) -> str`

	*	`(ed25519-verify public message signature) -> :nil | :t`

*	**`x25519` / `x25519-public`**: X25519 key exchange, RFC 7748: each side
	sends its public half and both get the same 32 bytes.

	*	`(x25519-public secret) -> str`

	*	`(x25519 secret point) -> str`

*	**`ecdsa-verify`**: The check of an ECDSA signature on P-256 or P-384,
	the curves `*ecdsa_p256*` and `*ecdsa_p384*`.

	*	`(ecdsa-verify curve public digest r s) -> :t | :nil`

*	**`ecdh-public` / `ecdh-shared`**: ECDH on the same curves, a point of a
	secret and the secret two sides share.

	*	`(ecdh-public curve secret) -> str`

	*	`(ecdh-shared curve secret public) -> :nil | str`

*	**`rsa-verify-pkcs1` / `rsa-verify-pss` / `rsa-hash`**: The check of an
	RSA signature, PKCS #1 v1.5 or PSS, with a hash of `:sha256`, `:sha384`
	or `:sha512`.

	*	`(rsa-verify-pkcs1 n e hash_name digest signature) -> :t | :nil`

	*	`(rsa-verify-pss n e hash_name digest signature) -> :t | :nil`

	*	`(rsa-hash hash_name data) -> :nil | str`

*	**`x509-parse` / `x509-pem`**: A DER certificate read into an Emap, and
	the DER certificates of a PEM stream.

	*	`(x509-parse der) -> :nil | cert`

	*	`(x509-pem stream) -> (der ...)`

*	**`x509-chain-check`**: A server's chain checked against the roots, the
	host name and the date.

	*	`(x509-chain-check certs host [roots now checked]) -> :nil | why not`

*	**`x509-roots` / `x509-root-file` / `x509-checked`**: The roots the
	host keeps, read once a task into `*x509_roots*`, the file they are
	read from, and the pairs found signed, kept in `*x509_checked*` and the
	file `lib/crypto/x509_checked`.

	*	`(x509-roots) -> (cert ...)`

	*	`(x509-root-file) -> :nil | path`

	*	`(x509-checked) -> Fset`

*	**`x509-sig-check` / `x509-signed?` / `x509-issued?` / `x509-host?`**:
	One signature, one certificate against its issuer, and a certificate
	against a host name.

	*	`(x509-sig-check kind key scheme hash_name data signature) -> :t | :nil`

	*	`(x509-issued? cert issuer [checked]) -> :t | :nil`

	*	`(x509-host? cert host) -> :t | :nil`

*	**`der-at` / `der-in` / `der-bytes` / `der-oid`**: DER reading helpers,
	one item, the items in one, its bytes, an object id as text.

Detail: `docs/ai_digest/crypto.md`.

## Checksums and Hash Trees

Checksums of data, and a tree of hashes that two sides compare a folder at a
time.

*	**`crc32` / `adler32`**: CRC-32 of PNG, zip and gzip, and Adler-32 of
	zlib, native; the sum before is passed in to sum a stream a part at a
	time, 0 to start a CRC-32, 1 an Adler-32.

	*	`(crc32 data [crc]) -> crc`

	*	`(adler32 data [adler]) -> adler`

*	**`hash-tree` / `hash-tree-root`**: A tree of things, each `(path hash
	[meta])`, a hash for each folder of what is in it, and the hash of the
	top, which is of all of it.

	*	`(hash-tree things) -> tree`

	*	`(hash-tree-root tree) -> hash`

*	**`hash-tree-kids` / `hash-tree-under`**: What is in a folder, and every
	path below it.

	*	`(hash-tree-kids tree folder) -> kids`

	*	`(hash-tree-under tree folder) -> paths`

*	**`hash-tree-compare`**: One folder of each side set against the other.

	*	`(hash-tree-compare mine theirs) -> (differ meta gone into only_mine
		only_theirs)`

*	**`hash-tree-text` / `hash-tree-read`**: A folder as lines of text, as it
	goes in a message, and back.

	*	`(hash-tree-text kids) -> str`

	*	`(hash-tree-read text) -> kids`

*	**`line-fields`**: The first `n` fields of a line, a space after each, and
	all that is after them as it is, a file's name with its spaces.

	*	`(line-fields line n) -> :nil | (field ... rest)`

## Big Numbers

`lib/math/bignum.inc` and `lib/math/montgomery.inc`: numbers of as many bits
as wanted, a nums of 26 bit limbs, the lowest first, for RSA and ECDSA.

*	**`bn-from-num` / `bn-from-bytes` / `bn-bytes`**: Made from a number or
	bytes, and back to bytes.

	*	`(bn-from-bytes data) -> nums`

	*	`(bn-bytes a len) -> str`

*	**`bn-add` / `bn-sub` / `bn-mul` / `bn-shl` / `bn-shr`**: Arithmetic.

	*	`(bn-mul a b) -> nums`

*	**`bn-cmp` / `bn-zero?` / `bn-bits` / `bn-bit` / `bn-zeros` / `bn-trim` /
	`bn-norm` / `bn-pad`**: Compares, bits, and limbs.

	*	`(bn-cmp a b) -> -1 | 0 | 1`

*	**`bn-modulus` / `bn-mod` / `bn-mulmod` / `bn-addmod` / `bn-submod` /
	`bn-powmod` / `bn-invmod` / `bn-reduce`**: Arithmetic mod a number.

	*	`(bn-modulus m) -> modulus`

	*	`(bn-powmod a e modulus) -> nums`

	*	`(bn-invmod a modulus) -> nums`

*	**`bn-mont` / `bn-to-mont` / `bn-from-mont` / `bn-mul-mont` /
	`bn-pow-mont` / `bn-inv-mont`**: Montgomery's multiply mod an odd
	number, by the native `bn-montmul`.

	*	`(bn-mont m) -> mont`

	*	`(bn-pow-mont a e mont) -> nums`

## Command-Line Options Parser

*	**`options`**: Parses CLI argument flags from a `stdio` object.

	*	`(options stdio optlist) -> :nil | args`

*	**`opt-flag` / `opt-num` / `opt-str` / `opt-nums`**: Declarative option
	flag handlers.

	*	`(opt-flag 'opt_var) -> args`

	*	`(opt-num 'opt_var) -> args`

	*	`(opt-str 'opt_var) -> args`

	*	`(opt-nums count 'opt_var) -> args`

*	**`opt-toggle` / `opt-pair` / `options-input`**: A flag that turns a
	setting over, a value of two parts, and a command's input, its files or
	stdin.

	*	`(opt-pair 'opt_var sep) -> args`

	*	`(options-input args fn) -> :nil | (fn stream)`

*	**`options-files`**: The files a command is to do: those named after it,
	or a line each of stdin if none is. With `exts` only those that end in one
	of them, `+source_exts` of `lib/files/files.inc` being what is source.

	*	`(options-files args [exts]) -> files`

## Date, Time, and Timezones

Calendar math, date formatting, and timezone lookups.

*	**`date`**: Returns current date and time components.

	*	`(date [seconds]) -> (second minute hour day month year dotw)`, `month`
		and `dotw`, the day of the week, from 0

*	**`encode-date` / `decode-date`**: Date string serialization and parsing.

	*	`(encode-date [td]) -> str`

	*	`(decode-date str) -> td`, as `date` gives

*	**`timezone-init` / `timezone-lookup`**: The machine's timezone set, UTC if
	there is none so named; and the zone of a place, an abbreviation or a
	title, or of one `field`, `:location` `:abbreviation` `:offset` `:title`.

	*	`(timezone-init tz_loc) -> tz`

	*	`(timezone-lookup query [field]) -> tz | :nil`

*	**`float-time`**: Returns the current time as fixed-point fractions, the
	seconds whole unless `smooth`, the hours of 12.

	*	`(float-time [smooth]) -> (seconds minutes hours)`

*	**`leapyear?`**: Leap year predicate.

	*	`(leapyear? year) -> :t | :nil`

*	**`days-in-month` / `days-in-year`**: Calendar interval calculations.

	*	`(days-in-month month year) -> days`

	*	`(days-in-year year) -> days`

*	**`day-of-the-week` / `month-of-the-year`**: Date component name lookups.

	*	`(day-of-the-week d) -> str`

	*	`(month-of-the-year m) -> str`

*	**`civil-from-days` / `days-from-civil`**: Days since 1970 and the year,
	month and day, each from the other.

	*	`(civil-from-days days) -> (year month day)`

	*	`(days-from-civil year month day) -> days`

*	**`time-from-date` / `check-date` / `date-dos`**: A date as seconds, a
	date checked, and a time as FAT's date and time stamps.

	*	`(time-from-date td) -> secs`

	*	`(date-dos stamp) -> (time date)`

*	**`timezone-offset-seconds`, `*local_timezone*`, `week_abbr` /
	`month_abbr`**: A zone's offset, the machine's zone, and the short
	names of days and months.

## Collections Framework

Object-oriented container hierarchy implementing maps, sets, and trees.

*	**`Map` / `Set`**: Abstract base classes for associative collections.

*	**`Emap`**: Environment-backed (`:hmap`) map.

	*	`(Emap [num_buckets]) -> emap`

*	**`Fmap` / `Fset`**: Fast hash map and set using bucketed `:pmap`/`:pset`
	storage.

	*	`(Fmap [num_buckets]) -> fmap`

	*	`(Fset [num_buckets]) -> fset`

*	**`Lmap` / `Lset`**: Linear property map and set backed by flat arrays.

	*	`(Lmap) -> lmap`

	*	`(Lset) -> lset`

*	**`Xmap` / `Xset`**: Hash map and set with custom equality and hashing
	functions.

	*	`(Xmap [num_buckets cmp_fnc hash_fnc]) -> xmap`

	*	`(Xset [num_buckets cmp_fnc hash_fnc]) -> xset`

*	**`gather`**: Extracts values from a collection for a list of keys.

	*	`(gather map|set [key] ...) -> (val|key|:nil ...)`

*	**`scatter`**: Bulk-inserts keys or key-value pairs into a collection.

	*	`(scatter map|set [key]|[key val] ...) -> map|set`

*	**`transfer`**: Transfers key-value pairs from a source to a destination
	map.

	*	`(transfer src_map dst_map [key val] ...) -> dst_map`

*	**`memoize`**: Evaluates and caches expressions in an `Fmap` or `Lmap`.

	*	`(memoize key form [num_buckets]) -> (eval form)`

*	**`tsort`**: Iterative topological sort using an explicit DFS work-stack.

	*	`(tsort roots dep_fnc) -> order`

*	**`tree-load` / `tree-save`**: Serializes and deserializes arbitrary
	collection trees to/from `.tre` format.

	*	`(tree-load stream) -> tree | :nil`

	*	`(tree-save stream tree [key_filters binary]) -> tree | :nil`

*	**`tree-encode` / `tree-decode`**: An atom of a tree as text the reader
	takes back the same, and that atom again.

	*	`(tree-encode atom) -> atom`

	*	`(tree-decode atom) -> atom`

*	**`Tree-node`**: A node of a tree of named nodes.

	*	`(Tree-node [name]) -> tree_node`

*	**`tree-load-all` / `tree-save-all`**: Every tree of a stream, and many
	to one, binary if asked.

	*	`(tree-load-all stream) -> (tree ...)`

	*	`(tree-save-all stream trees [key_filters binary]) -> trees | :nil`

*	**`tree-str` / `str-tree`**: A tree as its text, and the tree of a text
	or of its binary.

	*	`(tree-str tree) -> str`

	*	`(str-tree str) -> tree`

*	**`nums-width` / `nums-bytes`**: How many bytes an element of an array of
	numbers is, and all its elements as they are in memory.

	*	`(nums-width array) -> bytes`

	*	`(nums-bytes array) -> str`

*	**`:drop`**: Of a map, every entry a lambda is not `:nil` of let go of,
	and their keys given.

	*	`(. map :drop (lambda (key val) ...)) -> (key ...)`

*	**`buckets-empty`**: What the maps and sets of buckets let go of their
	items by, a part at a time, `:t` while there is more.

	*	`(buckets-empty this count width per) -> :t | :nil`

## Binary Structures, Bitfields, and Enumerations

`lib/class/struct.inc`, which every task has with no import.

*	**`structure`**: Declares binary struct field offsets and types, each a
	`name_field`, and `name_size`. The types are `byte` `ubyte` `short`
	`ushort` `int` `uint` `long` `float` `double` `fixed`, `ptr` and `pptr`, a
	pointer to one of those, `pbyte` and so on, `nodeid` and `netid`. Other
	lines are `(struct field size)`, `(offset field)`, `(align [n])` and
	`(union line ...)`, whose lines all start at the one place.

	*	`(structure name base [(type field ...)] ...)`

*	**`getf` / `setf`**: Accesses or mutates structure fields by offset metadata.

	*	`(getf obj field [offset]) -> value`

	*	`(setf obj field value [offset]) -> obj`

*	**`getf->` / `setf->`**: Batch struct field readers and writers.

	*	`(getf-> obj field|(field offset) ...) -> (val ...)`

	*	`(setf-> obj (field val [offset]) ...) -> obj`

*	**`enums`**: Declares sequential enumeration constants, each a
	`name_field`, and `name_size`. An `erange` is a run of `count`, its field
	the first; a `group` is lines whose fields are a run. Both have a
	`name_field_first` and a `name_field_last`, which `(within num
	name_field)` asks by.

	*	`(enums name base [(enum field ...)] [(erange field count)] [(group
		field line ...)] ...)`

*	**`enum-bind`**: The fields of a record of an `enums` bound from it, each
	to a var of its name, or taken apart by a pattern, by whichever read is
	the least work.

	*	`(enum-bind name seq field|(field pattern ...) ...) -> val`

*	**`bits`**: Declares bitmask constants, each a `name_field`, its mask, and
	a `name_field_bit`, its position, and `name_size`.

	*	`(bits name base [(bit field ...)] ...)`

*	**`bits?`**: Checks if any specified bits are set in a bitmask.

	*	`(bits? val mask ...) -> :t | :nil`

*	**`bit-mask`**: Combines multiple bit masks into a single integer.

	*	`(bit-mask mask ...) -> val`

## Debug Tools

`lib/debug/`: a stack of calls, a frame log for tuning an app, and the
loops of references that keep things from being freed.

*	**`frames.inc`**: Imported, `defun` and `defmethod` are redefined to push
	each call on `*stack_frame*`, its name and line.

*	**`FrameLog`**: A frame log: the time of each part of a frame, counts,
	and how the view turned, a line a second to a file.

	*	`(FrameLog file parts) -> log`

	*	`(. log :frame) -> log`

	*	`(. log :mark part) -> log`

	*	`(. log :line now rate head tail) -> seconds`

*	**`frame-mark`**: `(. log :mark part)`, or nothing if `log` is `:nil`, as
	it is in an app that is not being tuned.

	*	`(frame-mark log part)`

*	**`:add` / `:got` / `:turn` / `:ms` / `:quit`**: Its other methods.

*	**`loops` / `view-loops`**: Each counted link back to an owner, what
	holds itself round and is never freed.

	*	`(loops obj [kids]) -> ((holder key) ...)`

	*	`(view-loops view) -> ((holder key) ...)`

## Compiler, Assembler, and Build System

Virtual Processor compilation pipeline, code generation, and make engine.

The environment the assembler runs in, `within-compile-env`, is in every
task, and told in `docs/ai_digest/lisp_primitives.md`.

*	**`include`**: Imports a module into the active compilation environment,
	and is there only within one.

	*	`(include file)`

*	**`boot-image`**: Links compiled object files into a single boot image
	binary (`obj/<cpu>/<abi>/sys/boot_image`).

	*	`(boot-image [funcs abi cpu])`

*	**`make` / `make-all` / `remake` / `remake-all`**: This platform's code
	built, what has changed or all of it, and with `remake` the boot image.

	*	`(make [files abi cpu])`

	*	`(make-all [files abi cpu])`

	*	`(remake [files abi cpu])`

	*	`(remake-all [files abi cpu])`

*	**`make-platforms` / `make-all-platforms` / `remake-platforms` /
	`remake-all-platforms` / `remake-all-vp` / `make-app-platforms`**: The
	same for every platform, for the VP64 alone, and of the apps alone, a
	validate build with `validate`.

	*	`(make-platforms [validate])`, and `make-all-platforms`,
		`remake-platforms`, `remake-all-platforms` and `remake-all-vp` as it

	*	`(make-app-platforms [validate force])`

*	**`make-test`**: Benchmarking tool for build times.

	*	`(make-test [iterations abi cpu])`

*	**`def-func` / `def-func-end`**: Declares a native VP function boundary.

	*	`(def-func name [stack])`

	*	`(def-func-end)`

*	**`def-class` / `def-method`**: Declares class vtables and methods for the
	assembler.

	*	`(def-class class super &rest lines)`

	*	`(def-method class member)`

*	**`gen-vtable` / `gen-create` / `gen-type`**: Auto-generates standard VP
	class methods.

	*	`(gen-vtable class)`

	*	`(gen-create class [name])`

	*	`(gen-type class)`

*	**`entry` / `exit`**: Defines function register entry and exit contracts,
	of a method, or of a function of no class.

	*	`(entry class method in_regs)`, `(entry in_regs)`

	*	`(exit class method out_regs)`, `(exit out_regs)`

*	**`call` / `jump` / `s-call` / `s-jump` / `d-call` / `d-jump` / `r-call` /
	`r-jump` / `v-call` / `v-jump`**: Method calling conventions.

*	**`f-path` / `f-bind` / `v-bind`**: The path of a method's function, and
	its address loaded to a register, of a static method or of a virtual one
	by the object's vtable.

	*	`(f-path class method) -> path`

	*	`(f-bind class method reg)`

	*	`(v-bind class method [obj_reg reg])`

*	**`method-input` / `method-output` / `method-lookup`**: Compile-time
	signature introspection.

*	**`vp-alloc` / `vp-free`**: A function's frame, a `(structure slot 0 ...)`
	of typed slots, made and freed on the stack. A slot is memory, as
	written: no pass keeps one in a register.

	*	`(vp-alloc slot_size)` / `(vp-free slot_size)`

*	**`assign`**: Registers, memory and constants to registers, and a
	register to memory, in an order that is safe.

	*	`(assign [src] [dst])`

*	**`vp-rdef` / `vp-ddef` / `vp-fdef`**: Defines local VP integer, double and
	single register aliases.

	*	`(vp-rdef (alias ...) [regs])`

	*	`(vp-ddef (alias ...) [regs])`

	*	`(vp-fdef (alias ...) [regs])`

*	**`emit` / `emit-vp-code`**: VP machine instruction assembly.

*	**`abort` / `assert`**: Compilation assertions and emergency task aborts.

	*	`(abort [msg])`

	*	`(assert condition [msg])`

*	**`vpif` / `vpifnot` / `elseif` / `elseifnot` / `else` / `endif`,
	`switch` / `vpcase` / `vpcasenot` / `default` / `nextcaseif` /
	`nextcaseifnot` / `endswitch` / `break` / `breakif` / `breakifnot`,
	`loop-start` / `loop-end` / `loop-while` / `loop-whilenot` / `loop-until`
	/ `loop-untilnot` / `continue` / `continueif` / `continueifnot` /
	`repeatif` / `repeatifnot` / `exitif` / `exitifnot`, `goto` / `gotoif` /
	`gotoifnot`**: The structured code of the VP assembler, `lib/asm/code.inc`.

*	**`gotoif-lisp-args-len` / `gotoif-lisp-args-sig` /
	`gotoif-lisp-args-match` / `gotoif-lisp-args-type`, `validatecase`**: A
	binding's checks of its args, and code of the validate build alone.

*	**`f-entry` / `f-exit` / `l-entry` / `l-exit`,
	`trash-regs`, `signature`, `assign-src-type`**: A function's entry and
	exit, made code of a class, what it trashes, its args' signature, and
	what `assign` makes of a source.

*	**`vp-root` / `vp-index` / `vp-listing` / `vp-functions-of` / `insts-of`
	/ `regs-of` / `target-of` / `next-of` / `bit-of` / `declared-of` /
	`methods-of` / `called-of`, `*vp_root*`**: The VP of a build read back,
	`lib/asm/assembled.inc`, a function's instructions, registers, calls and
	what it declares, as the lint tools ask.

*	**`all-vp-files` / `make-bundles` / `make-time`,
	`opt-emit-list`**: What `make` builds and times, and the VP optimiser.

*	**`boot-funcs` / `image-funcs` / `image-has?`**: The functions a boot
	image holds, `lib/asm/boot_image.inc`.

	*	`(boot-funcs funcs [all]) -> funcs`

	*	`(image-funcs funcs cpu) -> funcs`

*	**`boot-id` / `boot-id-tree` / `boot-id-of`**: What a boot image was built
	from, as one hash, the same on every CPU, `lib/asm/boot_id.inc`: this
	node's image's, that of the same files as the tree has them now, and that
	of a list of files.

	*	`(boot-id) -> hex | ""`

	*	`(boot-id-tree) -> :nil | hex`

	*	`(boot-id-of files) -> hex`

## VP Translators

`lib/trans/`: the translators from VP to each native CPU, written in VP,
`arm64.vp` `x86_64.vp` `riscv64.vp` `la64.vp` `vp64.vp`, with
`vp_parse.vp` the parse of VP text they share.

*	**`emit-translate` / `vp-translate-text`**: VP to native code by the
	translator of this platform.

	*	`(emit-translate emit_code) -> func_binary`

	*	`(vp-translate-text text) -> func_binary`

*	**`vp-translate-save` / `vp-translate-to`**: A function's native code
	made and saved, for this platform or another.

	*	`(vp-translate-save entry [text])`

	*	`(vp-translate-to trans cpu abi name text)`

*	**`vp-bundle-read` / `vp-portable` / `vp-code-text` / `vp-entry-text` /
	`trans-name`**: A bundle of portable VP read, and the VP text of an
	entry.

	*	`(vp-bundle-read file dir) -> ((name text) ...)`

*	**`trans-driver` / `trans-helpers` / `trans-tables` / `trans-handler` /
	`trans-emit` / `trans-emit32` / `trans-vals-table` / `trans-range?` /
	`trans-within12?`**: What
	each CPU's translator is built of, `lib/trans/trans.inc`: the driver,
	its passes, and a routine for each op.

*	**`trans-call-fusion` / `trans-call-fusion-tables`**: The call fusion
	prepass of a CPU with a link register; `+trans_ops`, the ops the
	prepasses make, `lib/trans/trans_ops.inc`.

Detail: `docs/ai_digest/vp_translation.md`.

## Clipboard Service

RPC interface for sharing text with the host and desktop clipboards.

*	**`clip-put-rpc`**: Copies text to the system clipboard service.

	*	`(clip-put-rpc str)`

*	**`clip-get-rpc`**: Reads text from the system clipboard service.

	*	`(clip-get-rpc) -> str`

*	**`clip-service`**: The clipboard service of this desktop, or any on the
	machine.

	*	`(clip-service) -> :nil | net_id`

## Lock Service

Cluster-wide named locks, of one writer or of many readers
(`service/lock/app.inc`).

*	**`with-lock` / `with-read-lock` / `with-write-lock`**: A body run under a
	lock, let go of after it, or on an error, which then goes on up. The body
	is not run if the key is `:nil` or the lock is not had in the time, 10
	seconds if not said.

	*	`(with-lock key|(key [mode timeout_us]) body ...) -> value | :nil`

	*	`(with-read-lock key|(key [timeout_us]) body ...) -> value | :nil`

	*	`(with-write-lock key|(key [timeout_us]) body ...) -> value | :nil`

*	**`lock-claim-rpc`**: Acquires a named lock, `mode` `+lock_mode_write` if
	not said, or `+lock_mode_read`.

	*	`(lock-claim-rpc key [mode timeout_us]) -> :t | :nil`

*	**`lock-release-rpc`**: Releases a named lock.

	*	`(lock-release-rpc key [timeout_us]) -> :t | :nil`

*	**`lock-history-rpc`**: The last of what was locked and let go of, a line
	each.

	*	`(lock-history-rpc [timeout_us]) -> list | :nil`

*	**`lock-service` / `ensure-lock-service`**: The service, and the service
	waited for, for two seconds, as it may not be heard of in the first
	moments of a session.

	*	`(lock-service) -> netid | :nil`

Detail: `docs/ai_digest/lock_service.md`.

## Audio Service

Audio playback daemon interface (`service/audio/app.inc`).

A recording is played by one message, with no answer and nothing to feed:
the host does where in it to start, how long, its envelope, its pitch and
the rest. A stream is for sound made as it goes. `docs/lisp/audio.md`.

*	**`audio-service`**: The audio service of this desktop, or any on the
	machine.

	*	`(audio-service) -> :nil | net_id`

*	**`sfx-load` / `sfx-free`**: A recording loaded by the host, the one of
	it however many load it, and let go of.

	*	`(sfx-load file) -> :nil | sound`

	*	`(sfx-free sound)`

*	**`sfx-play`**: A sound played and forgotten, each option as it was
	recorded if not said.

	*	`(sfx-play sound [:offset s :duration s :delay s :adsr (a d s r)
		:volume v :pan p :pitch n]) -> :nil | voice`

*	**`sfx-hold`**: A sound kept going, round and round, till it is let go:
	said each frame with how it is to be now, the first with a voice of
	`:nil`. Not said for a second it is let go.

	*	`(sfx-hold voice sound [as sfx-play]) -> :nil | voice`

*	**`sfx-change`**: The volume, pan or pitch of a voice as it plays, or the
	volume and pan of a stream, come to over a moment.

	*	`(sfx-change voice [:volume v :pan p :pitch n]) -> :nil | voice`

*	**`Sounds`**: All the recordings of an app, loaded by the one call and let
	go of by the one, each by a name, `((name file ...) ...)`, a file as it is
	named in `root`, `media/sounds/`, without its `.wav`. `:pick` gives the
	`which`'th of a name's, or any one, `:play` plays any one. A name has none
	with no audio service, and to play it is nothing.

	*	`(Sounds rows [root]) -> sounds`

	*	`(. sounds :pick name [which]) -> :nil | sound`

	*	`(. sounds :many name) -> num`

	*	`(. sounds :play name [as sfx-play]) -> :nil | voice`

	*	`(. sounds :add name sound)`, `(. sounds :close)`

*	**`sfx-side` / `sfx-heard` / `sfx-fade`**: Which side of who hears it a
	sound is on, its pan, and how far off; and how loud, half as loud so far
	off as half, or all of it as near as `near` and gone `fade` further off.

	*	`(sfx-side off right) -> (side far)`

	*	`(sfx-heard off right half) -> (heard side)`

	*	`(sfx-fade off right near fade) -> (heard side)`

*	**`sfx-release` / `sfx-stop`**: A voice let go to die away, or stopped.

	*	`(sfx-release voice [seconds]) -> :nil | voice`

	*	`(sfx-stop voice) -> :nil | voice`

*	**`Loop`**: An engine, a loop of a recording kept going at a pitch,
	`lib/media/loop.inc`: two voices half the loop apart fading from one to
	the other, its pitch wobbling a little, and a third a little late, its
	echo. Told each frame how loud, at what pitch, and how loud the echo is.

	*	`(Loop file) -> loop`

	*	`(. loop :feed gain pitch echo dt) -> loop`

	*	`(. loop :close) -> loop`

The microphone and streams. What is heard is 16 bit mono at `+audio_rate`,
16000 a second, the rate of a voice; what a stream plays is 16 bit too, mono
or stereo, at a rate of its own. The host drivers do the device and the
conversion, `src/host/mic.h` and `src/host/mixer.h`; the SDL2 driver has no
microphone and says so. What is on another node can not be asked if it is
still there, so a listener says so again before `+audio_lease`, 5s, is out,
and a stream not written to for that long is closed. A desktop that is never
seen, `-hidden`, hears a tone of 440 a second and no device, for the tests,
`tests/release/audio_mic.lisp`. The `mic` command listens, says what it
heard, and writes it to a `.wav` or plays it back. On macOS the program the
host runs under, the terminal, has to be let use the microphone.

*	**`audio-listen-rpc`**: Has the microphone's pieces sent to a mailbox, as
	`+audio_heard`, a sequence number and the samples, every 20ms while
	there are any. Said again within the lease to go on. `:nil` if there is
	no microphone.

	*	`(audio-listen-rpc who) -> :t | :nil`

*	**`audio-hush-rpc`**: No more pieces to that mailbox. With the last
	listener gone the device is closed.

	*	`(audio-hush-rpc who)`

*	**`audio-stream-open-rpc`**: A stream, a sound played as it comes, a
	voice from far away or the sound of a film, of 1 or 2 channels at 8000 to
	48000 a second, mono at `+audio_rate` if not said. It starts once it has
	60ms, and again so after it runs dry, so a late piece is not a gap. Up to
	8 at once.

	*	`(audio-stream-open-rpc [rate channels]) -> :nil | handle`

*	**`audio-stream-write-rpc`**: The next of a stream, 16 bit samples, a
	frame each of its channels, the left first. No answer.

	*	`(audio-stream-write-rpc handle data)`

*	**`audio-stream-left-rpc`**: How many frames of a stream are still to be
	played, by which a player keeps its pictures to its sound.

	*	`(audio-stream-left-rpc handle) -> :nil | frames`

*	**`audio-stream-close-rpc`**: The stream stopped and forgotten.

	*	`(audio-stream-close-rpc handle)`

## Tracker Modules and Music

Tracker modules read into a song and played into frames of 16 bit stereo
(`lib/media/module.inc`, `lib/media/tracker.inc` and a reader a format).

*	**`module-read`**: Reads a module of any of the formats below into a song,
	those with a tag of their own first, a MOD last. `bare` leaves out the
	samples' bytes, for what only shows the song.

	*	`(module-read data [bare]) -> :nil | song`

*	**`mod-read` / `s3m-read` / `xm-read` / `it-read` / `med-read` /
	`ahx-read`**: The reader of each format: ProTracker MOD and its kin,
	Scream Tracker 3, FastTracker 2, Impulse Tracker, MED and OctaMED
	(MMD0 to MMD3), and AHX and HivelyTracker. Each takes the same
	arguments.

	*	`(mod-read data [bare]) -> :nil | song`

*	**`module-cell-text` / `module-note-text` / `module-cell-width` /
	`module-hex-digit` / `module-tagged?`**: A pattern's cells as their
	tracker shows them.

	*	`(module-cell-text song cell) -> str`

*	**`tracker-player`**: A player of a song at a rate of frames a second,
	its effects those of the song's `:mode`.

	*	`(tracker-player song rate) -> player`

*	**`tracker-next` / `tracker-tick` / `tracker-mix`**: The frames of the
	next tick, or a tick played and its frames mixed apart.

	*	`(tracker-next player) -> str`

	*	`(tracker-tick player) -> frames`

	*	`(tracker-mix player frames) -> str`

*	**`tracker-seek` / `tracker-skip` / `tracker-start` / `tracker-at`**:
	Moving a player on without mixing, or starting one where an order
	starts.

	*	`(tracker-seek player frames [from]) -> frames`

	*	`(tracker-at song rate start) -> player`

*	**`tracker-length` / `tracker-measure` / `tracker-measure-step`**: How
	long a song plays, all at once or a slice of time at a time.

	*	`(tracker-length song rate) -> frames`

	*	`(tracker-measure-step measure time) -> :nil | frames`

*	**`tracker-playing`**: The samples sounding now.

	*	`(tracker-playing player) -> (sample ...)`

*	**`tracker-voices` / `ahx-player` / `ahx-frames` / `med-frames`**: The
	players' own, with the `pt-`, `st3-`, `ft2-`, `it-`, `med-` and `ahx-`
	functions of each tracker's effects; the mixing, unpacking and
	widening are the natives `media-mix`, `media-itunpack` and
	`media-widen`.

*	**`spectrum-make` / `spectrum-bands`**: The power of frames of 16 bit
	stereo in bands of equal parts of an octave, in decibels, by the
	native `media-spectrum`. `media-fft`, `lib/media/fft.inc`, is the VP FFT
	this and `media_dct4` include.

	*	`(spectrum-make n rate bands [low]) -> spectrum`

	*	`(spectrum-bands spectrum pcm from) -> (decibels ...)`

*	**`mod-text` / `mod-cells` / `mod-pans` / `mod-speed` / `mod-tempo` /
	`mod-frames` / `mod-widen-kind` / `mod-widen`**: What the readers of
	every format share, `lib/media/mod.inc`: a name, a pattern of nothing, the
	Amiga's places of its channels, a header's speed and tempo, how many
	frames of a sample the file has, and those made the mixer's.

	*	`(mod-text data at n) -> str`

	*	`(mod-widen data at n kind bare) -> str`

*	**`Music` / `music-favourites` / `music-path`**: Music behind an app with
	no Jukebox window, `apps/media/jukebox/music.inc`: the user's Jukebox
	favourites or songs of the app's own, played quiet by a task on another
	node. An app gives it three mailboxes of its select list, `slot` the first
	of them, and hands it what comes to them.

	*	`(Music select slot) -> music`

	*	`(. music :start [((title path_or_url) ...)]) -> :t | :nil`

	*	`(. music :mail idx msg) -> :t | :nil`, `:nil` if it is the app's

	*	`(. music :move by) -> music`, `(. music :stop) -> music`

	*	`(. music :title) -> :nil | str`

	*	`(music-favourites) -> ((title url) ...)`, `(music-path url) -> path`

## Films and Coded Sound

Containers read as reels, a packet a frame, and decoders of the coded sound
they carry (`lib/media/`).

*	**`byte-u8` / `byte-s8` / `byte-u16` / `byte-u32` / `byte-u16-be` /
	`byte-u32-be`**: A number of a file held as a str, by its place, 0 past
	its end, `lib/media/bytes.inc`.

	*	`(byte-u8 data at) -> num`, and the rest as it.

*	**`reel-open` / `reel-packet` / `reel-codec` / `reel-frame` /
	`reel-close`**: A film or a sound file played by frame number, its kind
	by the end of its name.

	*	`(reel-open file [stream few]) -> :nil | reel`

	*	`(reel-packet reel n) -> :nil | str`

	*	`(reel-codec reel [scale]) -> :nil | codec`

	*	`(reel-frame codec n) -> :nil | canvas`

	*	`(reel-close codec) -> :nil`

*	**`reel-kind` / `reel-rescale`**: Registering a kind of reel, and a
	codec shown at another scale.

	*	`(reel-kind ext open packet codec frame [close])`

	*	`(reel-rescale codec scale) -> :nil | codec`

*	**`reel-wave` / `reel-pcm` / `reel-whole`**: A frame of sound drawn as a
	wave, the channels of a frame as doubles, and a float rate read whole.

	*	`(reel-wave canvas w h pcm) -> canvas`

*	**`mp4-reel` / `mp4-packet` / `mp4-codec` / `mp4-frame` / `mp4-close` /
	`mp4-tables`**: MP4 and QuickTime, `.mp4 .m4v .mov`, decoded by the
	host's H.264 and H.265.

	*	`(mp4-reel stream [few]) -> :nil | reel`

*	**`mkv-reel`**: Matroska and WebM; `mkv-locate`, `mkv-cluster-at`,
	`mkv-track-packet`, `mkv-frame-time`, `mkv-number` and `mkv-before?`
	find a frame's cluster as it is wanted.

	*	`(mkv-reel stream [few]) -> :nil | reel`

*	**`avi-reel` / `avi-packet` / `avi-codec` / `avi-frame` / `avi-close` /
	`avi-track-stream`**: RIFF AVI, OpenDML too; Motion JPEG by our own
	decoder, `avi-mjpeg-codec` and `avi-mjpeg-frame`, each sound track a
	stream of its own, `avi-ts-fill` and `avi-ts-seek`.

	*	`(avi-reel stream [few]) -> :nil | reel`

	*	`(avi-track-stream reel track) -> stream`

*	**`flm-open` / `flm-add` / `flm-close` / `flm-encode`**: Writing a film
	of our own format a frame at a time, encoded by a task of its own.

	*	`(flm-open stream format [rate]) -> film`

	*	`(flm-add film canvas) -> film`

	*	`(flm-close film) -> frames`

*	**`flm-reel` / `flm-packet` / `flm-codec` / `flm-decode` / `flm-frame` /
	`flm-convert` / `FLM-info` / `FLM-load`**: Reading a `.flm`, an older
	version converted, and its first frame loaded as an image.

	*	`(flm-convert in out [rate]) -> :nil | frames`

*	**`mp3-header` / `mp3-frames` / `mp3-decoder` / `mp3-frame` /
	`mp3-before`**: MPEG audio layer III, a frame to its samples; a file is
	a reel too, `mp3-reel`, `mp3-packet`, `mp3-codec` and `mp3-picture`.

	*	`(mp3-decoder) -> decoder`

	*	`(mp3-frame decoder frame) -> (left right)`

*	**`flac-info` / `flac-frame` / `flac-pcm`**: FLAC, lossless; a file is a
	reel too, `flac-reel`, `flac-packet`, `flac-codec` and `flac-picture`.

	*	`(flac-info stream) -> :nil | info`

	*	`(flac-frame info str) -> :nil | (chans bytes)`

*	**`aac-config` / `aac-track-config` / `aac-decoder` / `aac-decode`**:
	AAC-LC, a packet to 1024 samples a channel, more than two channels
	mixed down to two.

	*	`(aac-decoder config) -> decoder`

	*	`(aac-decode decoder packet) -> ((doubles) ...)`

*	**`sbr-new` / `sbr-read` / `sbr-apply` / `sbr-tables` / `ps-new` /
	`ps-read` / `ps-apply` / `ps-tables`**: HE-AAC's spectral band
	replication and HE-AAC v2's parametric stereo.

*	**`ac3-header` / `ac3-frame-info` / `ac3-decoder` / `ac3-block` /
	`ac3-frame` / `ac3-stereo`**: AC-3 and E-AC-3, a frame to its channels,
	and those made two.

	*	`(ac3-decoder header) -> decoder`

	*	`(ac3-frame decoder packet) -> ((doubles ...) ...)`

	*	`(ac3-stereo decoder chans) -> (left right)`

*	**`adpcm-ms-coefs` / `adpcm-ms-block` / `adpcm-ima-block` /
	`adpcm-pcm`**: Microsoft and IMA ADPCM, and PCM of 8, 16 or 24 bits, as
	an AVI or a WAV holds them.

	*	`(adpcm-ima-block str channels) -> (left right)`

*	**`bits-of` / `bits-get` / `bits-1` / `bits-skip` / `bits-at` /
	`bits-seek` / `bits-str` / `bits-huff` / `huff-table`**: A reader of
	bits, high first, and Huffman books read by native code.

	*	`(bits-of str) -> reader`

	*	`(bits-huff reader table) -> index`

	*	`(huff-table codes) -> nums`

*	**`mdct-imdct` / `mdct-tables` / `mdct-sine` / `mdct-kbd` /
	`mdct-pi`**: The IMDCT and its windows, sine and Kaiser-Bessel
	derived.

	*	`(mdct-imdct dct4 tables lines n) -> doubles`

*	**`noise-fill`**: The noise generator of AAC and AC-3, native.

	*	`(noise-fill doubles start end seed scale) -> seed`

## Sound Formats, Pipelines, and Voice

Sound as 16 bit mono samples at `+sound_rate`, through pipelines of stages
a task each, and voice between machines (`lib/media/`); what plays it is
the Audio service.

*	**`sound-info` / `sound-seconds`**: A sound file's format and length,
	by the loader of its kind.

	*	`(sound-info file) -> :nil | (rate channels bits byte_count)`

	*	`(sound-seconds file) -> num`

*	**`sound-loader` / `sound-loader-of`**: Registering a format, and the
	one of a file.

	*	`(sound-loader ext info head tail)`

*	**`WAV-info` / `WAV-head` / `WAV-tail`**: The WAV format, its head read,
	and written before and after a length is known.

	*	`(WAV-info stream) -> (rate channels bits byte_count) | (-1 -1 -1 -1)`

	*	`(WAV-head stream rate) -> stream`

	*	`(WAV-tail stream rate byte_count) -> stream`

*	**`sound-stage`**: A stage of `lib/streams/stages.inc`, run by
	`stages-run`, of one of those below.

	*	`(sound-stage fn [arg ...]) -> stage`

*	**`sound-mic` / `sound-tone` / `sound-from-file`**: Sources: the
	microphone, a tone, a sound file.

	*	`(sound-mic in out ctl)`

	*	`(sound-tone in out hz ms [level ctl])`

	*	`(sound-from-file in out path [ctl])`

*	**`sound-gain` / `sound-lowpass` / `sound-level`**: Filters: louder or
	quieter, a low pass, how loud each piece is told to a mailbox.

	*	`(sound-gain in out percent)`

	*	`(sound-lowpass in out hz)`

	*	`(sound-level in out who)`

*	**`sound-to-file` / `sound-speaker`**: Sinks: a file as it comes, the
	speaker at the pace it is heard.

	*	`(sound-to-file in out path)`

	*	`(sound-speaker in out)`

*	**`sound-map` / `sound-add` / `sound-peak` / `sound-sample` /
	`sound-write` / `sound-pieces` / `sound-stopped?` / `sound-order` /
	`sound-take`**: Pieces of samples within a stage: changed, mixed,
	measured, and numbered pieces put back in order.

	*	`(sound-map data fn) -> data`

	*	`(sound-add datas) -> data`

*	**`voice-start` / `voice-stop` / `voice-inbox` / `voice-to`**: Voice for
	any app: the microphone mailed to others, what they say played as it
	comes.

	*	`(voice-start [talk]) -> voice`

	*	`(voice-inbox voice) -> hex`

	*	`(voice-to voice to)`

	*	`(voice-stop voice)`

*	**`voice-mute` / `voice-duplex` / `voice-play` / `voice-tap`**: Muting,
	full duplex for headphones, a file played to those heard, and a tap
	that records it all.

	*	`(voice-mute voice on)`

	*	`(voice-duplex voice on)`

	*	`(voice-play voice path)`

	*	`(voice-tap voice mbox)`

*	**`voice-send` / `voice-hear` / `voice-mix` / `voice-stage` /
	`voice-piece` / `voice-sending?`**: The stages of voice, and
	`voice-mix` the tap's pieces made one sound, a source to a file.

## Voice Calls

`service/voice/app.inc`: voice between desktops, each heard by all the rest,
for any app. A call is said on the mesh by its name. Each desktop has one
voice service, `@Voice`, with its microphone and its speaker, in one call at
a time; an app asks it, and never has the microphone itself.

*	**`call-list` / `call-start` / `call-join` / `call-leave`**: The calls of
	the mesh, a new one of a name, and one joined by its id and left.

	*	`(call-list) -> ((id name) ...)`

	*	`(call-start name)`, `(call-join id)`, `(call-leave)`

*	**`call-watch` / `call-state-read` / `call-unwatch` / `call-put-away`**: A
	mailbox sent the state of the call here each time it changes, said again
	within `+call_lease` to go on; that state read, an Emap of `:id` `:name`
	`:muted` `:recording` `:headphones` `:inbox` `:members` `:talking`; no
	longer sent; and the call left as the app that showed it closes, unless
	another shows it as its own, `shows`.

	*	`(call-watch mbox [shows])`, `(call-unwatch mbox)`, `(call-put-away)`

	*	`(call-state-read msg) -> :nil | state`

*	**`call-mute` / `call-headphones` / `call-record` / `call-tap` /
	`call-play`**: None of what is said here sent; half duplex off, for
	headphones; all told that this desktop records; a mailbox sent all that is
	said and heard, for `voice-mix`; and a sound file sent in place of the
	microphone, `""` to stop it.

	*	`(call-mute on)`, `(call-headphones on)`, `(call-record on)`

	*	`(call-tap mbox)`, `(call-play path)`

*	**`call-service`**: The voice service of this desktop, or any on the
	machine.

	*	`(call-service) -> :nil | net_id`

## Network Stack and Protocols

TCP socket daemon interface (`service/net/app.inc`), URI codec
(`lib/net/url.inc`), JSON interchange (`lib/net/json.inc`), and
connection-pooled HTTP/1.1 client (`lib/net/http.inc`).

*	**`net-service`**: Discovers the active network service daemon mailbox.

	*	`(net-service) -> netid | :nil`

*	**`ensure-net-service`**: The same, waited for, and started if this
	machine has none.

	*	`(ensure-net-service) -> netid | :nil`

*	**`net-open-rpc`**: Establishes a client TCP connection, returning
	connected in/out stream pair.

	*	`(net-open-rpc host port) -> (client_in client_out) | :nil`

*	**`net-listen-rpc`**: Binds a listening port and forwards incoming
	connection offers to an accept mailbox.

	*	`(net-listen-rpc port accept_mbox) -> listener_handle | :nil`

*	**`net-accept-rpc`**: Accepts an incoming connection offer, returning
	connected in/out stream pair.

	*	`(net-accept-rpc offer_msg) -> (client_in client_out) | :nil`

*	**`net-close-rpc`**: Closes a TCP connection pair by aborting the client
	stream.

	*	`(net-close-rpc (client_in client_out))`

*	**`net-link-rpc`**: Initiates a network link connection to a target host and
	port via the `@Net` daemon, falling back to a direct link child task.

	*	`(net-link-rpc target) -> status | :nil`

*	**`net-beacon-rpc`**: Has a TCP link port said in the UDP beacons the
	service broadcasts on port 3334. There is no call to stop it.

	*	`(net-beacon-rpc port) -> status | :nil`

*	**`net-discover-rpc`**: Has the service make a mesh with the others it can
	reach, and listen for their beacons, or with `mesh_only` go by what the
	other services tell it.

	*	`(net-discover-rpc [mesh_only]) -> status | :nil`

*	**`net-peers-rpc` / `net-refused-rpc`**: What the service of this machine
	knows of the others, if each is linked, on the same build and of the same
	link; and the machines a door closed on lately, for speaking another link,
	with the first bytes of their hello.

	*	`(net-peers-rpc) -> :nil | ((system_id ip port linked build link)
		...)`

	*	`(net-refused-rpc) -> :nil | ((where head seconds) ...)`

*	**`net-what-is`**: What a machine of the mesh says it is, `arm64/Darwin`,
	`?` if none of its nodes is seen.

	*	`(net-what-is system) -> str`

*	**`net-links`**: The links of this node, `lib/net/links.inc`, a str each
	with the fields of `+link`, `service/net/struct.inc`.

	*	`(net-links) -> (link ...)`

*	**`mesh-hand-back`**: Said by a desktop as it goes, so the session that
	gave it the mesh port takes it back.

	*	`(mesh-hand-back [port]) -> :t`

*	**`url-parse`**: Parses an RFC 3986 URL into a property map.

	*	`(url-parse url_str) -> pmap`

*	**`url-format`**: Formats a URL property map into a canonical URL string.

	*	`(url-format u) -> str`

*	**`url-path-query`**: Combines normalized path and query parameters into a
	request URI path string.

	*	`(url-path-query u) -> str`

*	**`url-scheme-port`**: Resolves the default well-known port for standard URI
	schemes.

	*	`(url-scheme-port scheme) -> num`

*	**`url-encode`**: Vectorized percent-encoding with fast-path scanning.

	*	`(url-encode str [query_flag]) -> str`

*	**`url-decode`**: Vectorized percent-decoding for URI components.

	*	`(url-decode str [query_flag]) -> str`

*	**`url-query-parse`**: Parses a query string into a `pmap` of keyword symbols
	to decoded values.

	*	`(url-query-parse query_str) -> pmap`

*	**`url-query-format`**: Formats key-value pairs into a query string.

	*	`(url-query-format q) -> str`

*	**`json-to-tre`**: What JSON says, as a tree, to be used as it is or
	saved by `(tree-save)`: an object a `:pmap`, its keys keywords, an array
	a list. `false` and `null` are both `:nil`. It does not recurse.

	*	`(json-to-tre str_or_stream) -> tree`

*	**`json-from-tre`**: A tree as JSON. A map of any kind is an object, a
	set, a list or an array of numbers an array, and `:nil` is `null`.

	*	`(json-from-tre tree) -> str`

*	**`json-to-tre` / `json-from-tre`**: JSON as a tree to use or to save with
	`tree-save`, an object a pmap, its keys keywords; and a tree as JSON.

	*	`(json-to-tre str_or_stream) -> tree`

	*	`(json-from-tre tree) -> str`

*	**`http-request`**: Dispatches an HTTP/1.1 request with keep-alive connection
	pooling and framing detection.

	*	`(http-request method url [headers body dest_stream progress]) -> pmap
		| :nil`

*	**`http-get` / `http-post` / `http-head`**: Standard HTTP request methods.
	`http-get` follows an address that has moved, five times at most and never
	from https to http; `progress` is called as the body comes, with the bytes
	had and how many there are to be.

	*	`(http-get url [headers dest_stream progress]) -> pmap | :nil`

	*	`(http-post url body [headers dest_stream]) -> pmap | :nil`

	*	`(http-head url [headers]) -> pmap | :nil`

*	**`http-body-str`**: Reads an entire response body stream into a string and
	rewinds the stream to the beginning.

	*	`(http-body-str resp) -> str`

*	**`http-read-headers`**: Parses HTTP header fields into a lowercase keyword
	`pmap`.

	*	`(http-read-headers in_stream) -> pmap`

*	**`http-read-body`**: Decodes chunked, length-delimited, or EOF-framed
	payload into a destination stream. `progress` is called after each block
	with the bytes had and how many there are to be, `:nil` if not said.

	*	`(http-read-body in_stream [headers dest_stream progress]) -> stream`

*	**`http-pool-clear`**: Closes and flushes all idle TCP sockets in the HTTP
	connection pool.

	*	`(http-pool-clear)`

*	**`tls-open` / `tls-why` / `tls-close`**: TLS 1.3 and 1.2 for a client,
	what https is over, `lib/net/tls.inc`: a connection sealed between here
	and a host, which has shown by its certificates that it is the host, but
	with `unchecked`; why the last was not made; and one let go of. Its
	handshake, its records and its keys are its other `tls-` functions.

	*	`(tls-open host port [unchecked]) -> :nil | (in out state)`

	*	`(tls-why) -> :nil | str`

	*	`(tls-close conn)`

*	**`http-why`**: Why an HTTP response is not a success, if it is not.

	*	`(http-why resp) -> :nil | str`

*	**`json-get`**: What an address gives, JSON, parsed: an object or an array.
	`:nil` if nothing came, or a status that is not 200, or it does not parse.
	`lib/net/json_get.inc`.

	*	`(json-get url) -> :nil | value`

*	**`url-moved`**: Where an address says to go instead, its `Location`: a
	whole address, or one from the host's root, or from where it is.

	*	`(url-moved base to) -> url`

*	**`url-kept-path`**: Where a thing fetched is kept, by its address.

	*	`(url-kept-path root url [decode]) -> path`

## Mesh Keys

`service/net/keys.inc`: the keyring of a machine, the mesh keys it holds, each
a file of the folder `keys/` by its name. The one in use is the file
`mesh_key`, which the Net service watches and joins by. Each call takes the
root of a tree last, this one's if not given. Those that change a thing give
`:nil` if they did not.

*	**`keys-names` / `keys-in-use` / `keys-name?` / `keys-file`**: The keys
	held, the name of the one in use, if a name is one a key may have, and a
	key's file.

	*	`(keys-names [root]) -> (name ...)`

	*	`(keys-in-use [root]) -> :nil | name`

	*	`(keys-name? name) -> :nil | :t`

	*	`(keys-file name [root]) -> path`

*	**`keys-new` / `keys-take` / `keys-take-text` / `keys-keep`**: A key put
	in the keyring by a name no other has: one made at random, one of a file
	of the host, one given as 64 hex digits or a passphrase, and the one in
	use.

	*	`(keys-new name [root]) -> :nil | :t`

	*	`(keys-take name file [root]) -> :nil | :t`

	*	`(keys-take-text name text [root]) -> :nil | :t`

	*	`(keys-keep name [root]) -> :nil | :t`

*	**`keys-use` / `keys-rename` / `keys-remove`**: A key put in use, the Net
	service ending its links and joining those with it; and one renamed or
	taken out, which leaves the one in use as it is.

	*	`(keys-use name [root]) -> :nil | :t`

	*	`(keys-rename old new [root]) -> :nil | :t`

	*	`(keys-remove name [root]) -> :nil | :t`

*	**`door-key` / `keys-print`**: The key of a file, `mesh_key` if not said,
	its 32 bytes, `service/net/door.inc`; and a key's fingerprint, four groups
	of four hex digits, which two people say to each other to know they hold
	the same one.

	*	`(door-key [file]) -> :nil | key`

	*	`(keys-print key) -> str`

Detail: `docs/ai_digest/mesh_net.md`.
