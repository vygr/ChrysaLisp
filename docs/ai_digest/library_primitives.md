# Library and System Primitives

This document covers the system interfaces, class libraries, and support
modules provided across the ChrysaLisp OS.

## System Kernel and Task Management

Low-level primitives for task concurrency, cooperative multitasking, and system
introspection.

*	**`kernel-stats`**: Retrieves runtime telemetry from the local kernel.

	*	`(kernel-stats) -> (task_count mem_used mem_avail max_stack idle_time)`

	`idle_time` is how long, in microseconds and in all, the node has had no
	task ready to run. Ask twice: what of the time between was not idle is
	how hard the node worked, one task flat out is all of it, forty asleep
	are none.

*	**`load-path`**: Returns the relative directory path where compiled object
	files are loaded for the current architecture.

	*	`(load-path) -> str`

*	**`os` / `cpu` / `abi`**: Returns the target host OS, CPU architecture, and
	ABI symbols.

	*	`(os) -> sym`

	*	`(cpu) -> sym`

	*	`(abi) -> sym`

*	**`task-flags`**: Retrieves the status and signal flags of the current task.

	*	`(task-flags) -> flags`

*	**`task-mbox`**: Returns the primary mailbox `netid` allocated for the
	current task.

	*	`(task-mbox) -> netid`

*	**`task-count`**: Adjusts or queries the task load bias on the current node.

	*	`(task-count bias) -> num`

*	**`task-sleep`**: Cooperatively suspends the task for a duration in
	microseconds (`0` yields the CPU).

	*	`(task-sleep usec) -> :t`

*	**`task-slice`**: Cooperatively yields execution if the current task
	timeslice has expired.

	*	`(task-slice) -> :t`

*	**`task-mboxes`**: Allocates an array containing the task's primary mailbox
	and `size - 1` new disposable mailboxes.

	*	`(task-mboxes size) -> ((task-mbox) [temp_mbox] ...)`

*	**`task-nodeid`**: Extracts the 16-byte `node_id` component from a mailbox
	or the current task.

	*	`(task-nodeid [mbox]) -> nodeid`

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

## Distributed Messaging (Mail System)

Location-transparent inter-process communication built on ephemeral, disposable
`netid` addresses.

*	**`mail-mbox`**: Allocates a locally unique, disposable mailbox `netid`.

	*	`(mail-mbox) -> netid`

*	**`mail-declare`**: Advertises a named service endpoint across the cluster.

	*	`(mail-declare mbox name info) -> entry`

	The entry is a str of the service's key, of the class `:entry`. The
	service is there as long as the entry is held, and is forgotten when
	it is let go of: at its task's end, as an error goes up past it, or by
	`(setq entry :nil)`.

*	**`mail-nodes`**: Returns all active node IDs discovered on the network.

	*	`(mail-nodes) -> (node_id ...)`

*	**`mail-enquire`**: Queries the cluster for service entries matching a name
	prefix.

	*	`(mail-enquire prefix) -> (service_entry ...)`

*	**`mail-poll`**: Non-blocking inspection of mailboxes for pending messages.

	*	`(mail-poll mboxs) -> :nil | index`

*	**`mail-validate`**: Checks whether a mailbox ID is currently valid.

	*	`(mail-validate mbox) -> :t | :nil`

*	**`mail-read`**: Blocks until a message is received in the specified
	mailbox.

	*	`(mail-read mbox) -> msg`

*	**`mail-select`**: Blocks on a list of mailboxes, returning the index of the
	first ready mailbox.

	*	`(mail-select mboxs) -> index`

*	**`mail-send`**: Dispatches a message to a destination `netid`.

	*	`(mail-send mbox obj)`

*	**`mail-timeout`**: Schedules a timeout signal message sent to a mailbox.
	Passing `0` cancels the timeout.

	*	`(mail-timeout mbox ns id) -> mbox`

*	**`mail-read-timeout`** / **`mail-timeout-read`**: Reads a reply message from
	a mailbox with an architecture-scaled timeout (defaults to 1s), returning
	`:nil` if expired or the message received.

	*	`(mail-read-timeout mbox [timeout_us]) -> msg | :nil`

	*	`(mail-timeout-read mbox [timeout_us]) -> msg | :nil`

*	**`mail-waiting?`**: Mail is waiting in a mailbox now, nothing read. A
	task sent more than it need do keeps what it is asked and does the last
	once none is waiting.

	*	`(mail-waiting? mbox) -> :t | :nil`

## Platform Implementation Interface (PII)

Direct primitives bridging ChrysaLisp to host operating system drivers.

*	**`pii-dirlist`**: Reads the contents of a directory on the host file
	system.

	*	`(pii-dirlist path) -> info`

	*	The info is each entry as its name, a comma, its kind and a comma:
		`f` a file, `d` a folder, `l` a link to a file. `.` and `..`, a link
		to a folder, and anything else, are left out, so a walk of the tree
		can not go round a link for ever. `(dir-list path)` gives it as two
		lists, the names and the kinds.

*	**`pii-fstat`**: Retrieves file status metadata from the host file system.

	*	`(pii-fstat path) -> (mtime fsize mode) | :nil`

*	**`pii-read-char` / `pii-write-char`**: Unbuffered character I/O on host
	file descriptors.

	*	`(pii-read-char fd) -> char`

	*	`(pii-write-char fd char) -> char`

*	**`pii-remove`**: Deletes a file on the host file system.

	*	`(pii-remove path) -> num`

*	**`pii-time`**: Reads the host high-resolution monotonic timer in
	nanoseconds.

	*	`(pii-time) -> ns`

*	**`pii-exit`**: Terminates the Virtual Processor node cleanly.

	*	`(pii-exit)`

*	**`pii-spawn`**: Starts another node, the same host program and boot
	image as this one, with the given command line arguments. Gives its
	process id, or -1.

	*	`(pii-spawn args) -> pid | -1`

*	**`pii-pid`**: The process id of this node.

	*	`(pii-pid) -> pid`

*	**`pii-alive`**: Is the process with this id running ?

	*	`(pii-alive pid) -> :nil | :t`

*	**`pii-cpus`**: The number of processors the machine has online.

	*	`(pii-cpus) -> num`

*	**`pii-memory`**: The physical memory of the machine, in bytes.

	*	`(pii-memory) -> bytes`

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

*	**`node-start`**: This node is node 0 of `total`, start the others,
	linked as `pairs` has them. Under the other three.

	*	`(node-start total pairs [fronts kind script]) -> (pid ...)`

*	**`node-link`**: Starts a shared memory link on this node, the node at
	the other end starts one of the same name.

	*	`(node-link name) -> net_id`

*	**`node-auto`**: Sizes the network to this machine. Starts nodes till
	there are `per_cpu` for each processor, default 1, and no more than 32,
	and waits till they are seen.

	*	`(node-auto [per_cpu]) -> (pid ...)`

## File and Directory Utilities

Filesystem traversal, dependency analysis, and path resolution.

*	**`files-all`**: Recursively discovers all files matching extensions from a
	root directory.

	*	`(files-all [root exts cut_start cut_end]) -> paths`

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

	*	`(files-classes-info [forced]) -> :nil | class_db`

*	**`files-function-info`**: Builds or loads the cached function database
	(`func_db.tre`).

	*	`(files-function-info [class_db]) -> :nil | func_db`

*	**`files-all-vp-source`**: Returns all VP source files topologically sorted
	by dependency.

	*	`(files-all-vp-source) -> ordered_files`

*	**`url-ext`**: Path autocompletion helper for command prompts.

	*	`(url-ext url cx [ctx]) -> str`

*	**Cache**, `lib/files/cache.inc`: what an app makes at run time and
	keeps, so it is made the once. On disk in `cache/<app>/`, a file named
	by the hash of what it is and the text of the files whose code makes
	it, so a change to that code finds nothing kept and it is made again;
	in a node's memory, an object for all its tasks. Made with no lock,
	written under the lock of the app's folder, the folder trimmed to a
	size, the oldest first. Space's rocks, Water's stones and chunks,
	Drive's circuit, chunks and cars, Molecule's atoms.

	*	`(cache-made app what sources make [keep_most]) -> str`, the bytes
		kept, or made by make, a function of none, and kept.

	*	`(cache-imports file) -> paths`, a file and all it imports on
		through, the shaders they load and the natives they bind: the
		sources of what a file's code makes.

	*	`(cache-kept what sources make) -> obj`, `(cache-find what sources)
		-> :nil | obj`, `(cache-keep what sources obj) -> obj`: an object
		kept in the node's memory; `(cache-flush)` lets go of those nothing
		holds.

	*	`(cache-key what sources) -> str`, `(cache-read file) -> :nil |
		str`, `(cache-trim folder keep_most [spare])`.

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

*	**`gui-rpc`**: Sends an RPC message to the GUI compositor task.

	*	`(gui-rpc (view cmd)) -> :nil | view`

*	**`gui-add-front-rpc` / `gui-add-back-rpc`**: Adds a view to the front or
	back of the compositor hierarchy.

	*	`(gui-add-front-rpc view) -> view`

	*	`(gui-add-back-rpc view) -> view`

*	**`gui-sub-rpc`**: Removes a view from the compositor hierarchy.

	*	`(gui-sub-rpc view) -> view`

*	**`gui-logout-rpc` / `gui-quit-rpc`**: Terminates the desktop session.

	*	`(gui-logout-rpc) -> :nil`

	*	`(gui-quit-rpc) -> :nil`

*	**`view-locate`**: Calculates coordinates to center or dock a view.

	*	`(view-locate w h [p]) -> (x y w h)`

*	**`view-fit`**: Clamps coordinates to fit within the visible display bounds.

	*	`(view-fit x y w h) -> (x y w h)`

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

	*	`(pixmap-read pixmap stream type) -> :nil | pixmap`

	*	`(pixmap-write pixmap stream type) -> pixmap`

*	**`canvas-info`**: Inspects image headers without loading the full bitmap.

	*	`(canvas-info file) -> (width height type) | (-1 -1 -1)`

*	**`canvas-load` / `canvas-save`**: Loads or saves an image canvas.

	*	`(canvas-load file flags [swap_mode]) -> :nil | canvas`

	*	`(canvas-save canvas file type &rest optionals) -> :nil | canvas`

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

*	**`texture-metrics`**: Returns the dimensions and handle of a GPU texture.

	*	`(texture-metrics texture) -> (handle width height)`

*	**`CPM-info` / `CPM-load` / `CPM-save`**: ChrysaLisp Pixmap format handler.

*	**`CWB-info` / `CWB-load`**: ChrysaLisp Vector Canvas format handler.

*	**`TGA-info` / `TGA-load`**: Truevision TGA image loader.

*	**`SVG-info` / `SVG-load`**: Scalable Vector Graphics loader.

## UI Declarative Tree Builders

Macros for assembling declarative widget hierarchies.

*	**`ui-root` / `ui-element`**: Base macros for defining component trees.

	*	`(ui-root name constructor [props] [body ...]) -> view`

	*	`(ui-element name constructor [props] [body ...]) -> view`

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

	*	`(ui-title name [props]) -> title`

	*	`(ui-md name [text_lines] [props] [body ...]) -> md`

*	**`ui-textfield` / `ui-slider` / `ui-scroll` / `ui-spinner`**: Interactive controls.

	*	`(ui-textfield name [props]) -> textfield`

	*	`(ui-slider name [props]) -> slider`

	*	`(ui-scroll name flags [props] [body ...]) -> scroll`

	*	`(ui-spinner name [props]) -> spinner`

*	**`ui-radio-bar` / `ui-toggle-bar` / `ui-tool-bar`**: Bar containers.

	*	`(ui-radio-bar name symbols [props]) -> radiobar`

	*	`(ui-toggle-bar name symbols [props]) -> radiobar`

	*	`(ui-tool-bar name [props] [body ...]) -> flow`

*	**`ui-canvas` / `ui-vdu` / `ui-backdrop` / `ui-stroke` / `ui-progress`**: Specialized display widgets.

	*	`(ui-canvas name width height scale [props]) -> canvas`

	*	`(ui-vdu name [props]) -> vdu`

	*	`(ui-backdrop name [props] [body ...]) -> backdrop`

	*	`(ui-stroke name [props]) -> stroke`

	*	`(ui-progress name [props]) -> progress`

*	**`ui-files`**: Hierarchical filesystem tree browser widget.

	*	`(ui-files name title event [props]) -> files`

*	**`ui-tool-tips`**: Attaches tooltip strings to children of a container.

	*	`(ui-tool-tips view tips)`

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

*	**`mat3x2-mul`**: Multiplies two 3x2 fixed point matrices, the one on
	the right first; the output may be either input.

	*	`(mat3x2-mul ma mb [out]) -> out`

*	**`mat3x2-vec2-mul`**: Multiplies path vertices by a 3x2 transformation
	matrix.

	*	`(mat3x2-vec2-mul m3x2 src dst) -> dst`

*	**`path-svg`**: Tokenizes SVG path commands and coordinate tokens.

	*	`(path-svg d) -> commands`

*	**`vector-bounds-2d` / `vector-bounds-3d` / `vector-bounds-sphere`**: Bounding
	volume calculations.

	*	`(vector-bounds-2d paths) -> (min_v2 max_v2)`

	*	`(vector-bounds-3d verts [stride]) -> (min_v3 max_v3)`

	*	`(vector-bounds-sphere verts [stride]) -> (center_v3 radius)`

*	**`vector-point-in-polygon`**: Tests if a 2D point is enclosed by a polygon.

	*	`(vector-point-in-polygon p paths winding_mode) -> :t | :nil`

*	**`vector-perp-2d` / `vector-det` / `vector-cross-3d`**: Vector products.

	*	`(vector-perp-2d (x y)) -> list`

	*	`(vector-det (x1 y1) (x2 y2)) -> num`

	*	`(vector-cross-3d (x1 y1 z1) (x2 y2 z2)) -> list`

*	**`vector-intersect-2d` / `vector-intersect-lines-2d`**: 2D line
	intersection solvers.

	*	`(vector-intersect-2d l1_p1 av l2_p1 bv) -> (ix iy)`

	*	`(vector-intersect-lines-2d l1_p1 l1_p2 l2_p1 l2_p2) -> (ix iy)`

*	**`vector-collide-lines-2d` / `vector-collide-thick-lines-2d`**: Collision
	detection tests.

	*	`(vector-collide-lines-2d l1_p1 l1_p2 l2_p1 l2_p2) -> :t | :nil`

	*	`(vector-collide-thick-lines-2d l1_p1 l1_p2 l2_p1 l2_p2 r) -> :t | :nil`

*	**`vector-length` / `vector-dist` / `vector-sdist`**: Distance and norm
	calculators.

	*	`(vector-length p) -> double`

	*	`(vector-dist p1 p2) -> double`

	*	`(vector-sdist p1 p2) -> double`

*	**`vector-dist-to-line` / `vector-sdist-to-line`**: Point-to-line segment
	distance calculations.

	*	`(vector-dist-to-line p p1 p2) -> double`

	*	`(vector-sdist-to-line p p1 p2) -> double`

*	**Closed curves**, `lib/math/curve.inc`: a curve is two doubles, its xs
	and zs, a closed line of samples round a loop.

	*	`(curve-controls shape lobes n radius spread skew picks wander wide
		swell) -> ((x z) ...)`: control points round a `:loop`, a `:knot` (a
		Lissajous figure of so many lobes, one crossing fewer) or a `:ring`
		(twice round, crossing itself lobes times), each wandered by two picks
		from 0 to 1, `(iso-picks)`.
	*	`(curve-dense controls fine fine_most) -> (xs zs)`: the closed
		centripetal Catmull-Rom spline through them, no loops or cusps.
	*	`(curve-resample xs zs most) -> (xs zs step)` along the straights,
		`(curve-resample-spline xs zs most)` along the Catmull-Rom curve
		through the samples: a whole number round, each step apart, a little
		over most.
	*	`(curve-turn xs zs i) -> double`: how sharp it turns at sample i, 1
		over the radius, plus to the left; `(curve-ways xs zs step smooth) ->
		(txs tzs ks)`, its way along and its sharpness smoothed;
		`(curve-smooth? xs zs kink)`, no step turning more than a cos from the
		one before.
	*	`(curve-round xs zs step most least span look passes) -> (xs zs
		step)`: none turning tighter than least round, the stretch round
		each that does eased, its turn spread along it, then resampled along
		its spline; a curve with none as it was.
	*	`(curve-grid xs zs cell)`, `(curve-near grid cell x z)`, `(curve-crosses
		xs zs grid cell far) -> ((i j) ...)` where it crosses itself, `(curve-clear?
		xs zs grid cell gap far crosses near)` whether parts far apart along it
		keep gap apart, `(curve-sine txs tzs i j)`, `(curve-apart i j n)`.

*	**Profiles**, `lib/math/profile.inc`: the heights of a closed curve.

	*	`(profile-make n step high grade crosses clears picks shape) ->
		doubles`: waves round it, as high as high, no steeper than grade and no
		sharper than a radius, then the parts over and under each crossing
		bumped apart by just its clear, all found at once; shape is `(waves
		shortest radius crest less tries room share slope)`.
	*	`(profile-steepest hs step)`, `(profile-sharpest hs step)`,
		`(profile-box hs w)` the running mean, `(profile-solve rows wants)` a
		few equations by elimination.

## 3D Mathematics, Meshes, and Isosurfaces

3D matrices, camera frustums, marching-cubes isosurfaces, and scene graphs.

*	**`mat3x2-f` / `mat3x2-rotz-f` / `mat3x2-skewx-f` / `mat3x2-skewy-f`**: 3x2
	transformation matrix constructors.

*	**`mat3x2-mul-f`**: Multiplies two 3x2 fixed-point matrices.

	*	`(mat3x2-mul-f mat3x2_a mat3x2_b) -> mat3x2-f`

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

*	**`Mesh` / `Mesh-sphere` / `Mesh-cylinder` / `Mesh-torus` / `Mesh-iso` / `Mesh-obj` / `Mesh-data`**:
	3D triangle mesh representations.

*	**`Scene` / `Scene-node` / `Scene-object`**: Hierarchical 3D scene graph.

*	**`iso-surface`**: Calculates marching-cubes triangle facets from an 8-corner
	voxel grid cell.

	*	`(iso-surface grid isolevel) -> tris`

*	**`vertex-interp`**: Interpolates coordinates along a grid edge.

	*	`(vertex-interp isolevel p1 p2 valp1 valp2) -> p`

*	**`opt-mesh` / `opt-vector`**: Welds duplicate vertices in a 3D mesh.

	*	`(opt-mesh verts norms tris) -> (new_verts new_norms new_tris)`

	*	`(opt-vector vector part) -> (new_vector new_indices)`

*	**`gen-norms`**: Generates face normals across triangle vertices.

	*	`(gen-norms verts tris) -> (norms new_tris)`

*	**`Iso` / `Iso-sphere` / `Iso-cube` / `Iso-tetra` / `Iso-capsule`**: Volumetric
	implicit field definitions, `lib/mesh/surface.inc`.

*	**`Iso-field`**: The base of a shape's field: size cubed samples, each at its
	place in the cube -1 to 1, the shape a method `(:field x y z)`, a near
	distance to its surface, less than 0 inside, made a mesh by `(Mesh-iso iso
	+double_0)`. The craft of Flight, Space's buoy and missile, and Water's
	sandstone and basalt columns are each one.

	*	`(iso-smooth-min a b k)`: the least of two distances blended over `k`,
		so parts run together; `(iso-len2 a b)`, `(iso-len3 a b c)`,
		`(iso-segment x y z ax ay az bx by bz)`, how far a place is from a line.
	*	`(iso-picks seed n)`, n numbers from 0 to 1 of a seed, the same on every
		node, of `(iso-rnd state) -> (number state)`; `(iso-way a b [r])`, a way
		out of two of them, of length 1 or r.

*	**Solids along a line**, `lib/mesh/`: a kit whose every solid is
	closed and wound right.

	*	`path.inc`: `(path-make xs zs hs txs tzs banks step half) -> spine`, a
		road's frames; `(path-frames origins acrosses unders ways ups banks
		half alongs [loop])`, any line's; `(path-at spine i d drop) -> (p up)`
		d across and drop under, banked, `(path-level spine i d rise)`,
		`(path-way spine i)`, `(path-out spine i side)`, `(path-along spine i
		t)`, `(path-lift spine i d)`, `(path-index spine i)`.
	*	`solid.inc`: `(solid-make)`, `(solid-face s a b c d n0 n1 attrs_a
		attrs_b attrs_c attrs_d [out])` two triangles turned as out says,
		`(solid-prism s corners lo hi attrs)`, `(solid-verts s)`, `(solid-box
		s)`.
	*	`sweep.inc`: `(sweep-along s spine i0 i1 section attrs [open t0 t1])`,
		`(section i) -> ((d drop kind [from to]) ...)` counter clockwise
		looking back along, `(attrs along across kind) -> doubles`; `t0` and
		`t1` begin and end it between samples; its caps as its sections lie.
	*	`check.inc`: `(mesh-edges verts stride) -> (open doubled)`,
		`(mesh-misturned verts stride) -> count`; and the land scanner's,
		each of a fault a tool must not make: `(mesh-slope verts t
		stride)`, `(mesh-steep verts stride slope)` the triangles steeper
		than a land's slopes but not walls, `(mesh-folds verts stride
		turn)` two triangles over a knife edge's crest, `(mesh-hairs verts
		stride near) -> (pairs slivers)` vertices a hair apart and slivers,
		`(mesh-overshoot verts stride x0 z0 cell tol)` a point between a
		grid's places above or below its cell's corners, a horn or a pit.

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
		cutting's top eased, `(land-crease a b k)`, then hard;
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

*	**`Iso-rock`**: A rock, `lib/mesh/rock.inc`, `(Iso-rock size seed squash cuts
	bites [mid])`: a ball squashed along its axes, lumped and ridged by the
	shaders' own noise, cut by planes and bitten by balls. Space's rocks and
	Water's boulders.

*	**Morph**, `lib/mesh/morph.inc`: levels of detail of one thing, each
	corner of a finer mesh given the nearest place to it of a coarser one
	and the normal there, for a vertex shader to bring the one to the
	other's shape as it goes further off, so none pops where they change
	places. A mesh is its corners, seven floats each, x y z w and the
	normal, three a triangle. Drive's trees and cars, Space's rocks,
	Water's stones and weed. `docs/lisp/mesh.md`.

	*	`(mesh-morph fine coarse) -> floats`, each corner of fine then its
		place and normal on coarse, thirteen floats; coarse `:nil`, the
		coarsest, its own.

	*	`(mesh-grid corners) -> (starts order place dims)`, the triangles
		in a grid of cells by their middles, for `(mesh-nearest)`.

	*	`(mesh-nearest verts stride at corners starts order place dims) ->
		verts`, native, `lib/mesh/lisp.vp`: for each vertex of verts, its x
		y z first, the nearest place of the surface and its normal written
		at `at`, looked for in rings of cells round its own, Ericson's
		closest point of a triangle.

## XML and Markup Parsing

*	**`XML-parse`**: Tokenizes an XML/SVG stream and invokes callback handlers
	for tags, attributes, and body text.

	*	`(XML-parse stream fnc_in fnc_out fnc_text)`

## Text Buffers, Highlighting, and Regex Search

Multi-cursor text engine, syntax coloring, pattern queries, and regex substitution.

*	**`Buffer` / `Document`**: Multi-cursor document buffer models.

*	**`Syntax`**: Tokenizes source text and maps tokens to syntax highlight
	styles.

*	**`Dictionary`**: Prefix-indexed dictionary with auto-complete support.

*	**`Search` / `Substr` / `Kmplps` / `Regexp`**: Text search engines.

*	**`found?` / `match?` / `matches` / `substr`**: Pattern searching.

	*	`(found? text substr) -> :t | :nil`

	*	`(match? text regexp) -> :t | :nil`

	*	`(matches text regexp) -> matches`

	*	`(substr text substr) -> matches`

*	**`query`**: Compiles a search query engine and metadata.

	*	`(query pattern whole_words regexp) -> (engine meta pattern)`

*	**`replace-compile`**: Compiles a substitution string supporting `$1`
	capture group references.

	*	`(replace-compile rep_str) -> compiled`

*	**`replace-matches` / `replace-regex` / `replace-str`**: Executes text
	replacement.

	*	`(replace-matches text match_lst compiled) -> text`

	*	`(replace-regex text pattern compiled) -> text`

	*	`(replace-str text pattern compiled) -> text`

*	**`replace-edits` / `replace-regex-edits` / `replace-str-edits`**: Generates
	`(start end rep_str)` edit operations for document buffers.

	*	`(replace-edits text match_lst compiled) -> edits`

*	**`escape-regexp`**: Escapes regex metacharacters in a literal string.

	*	`(escape-regexp str) -> str`

*	**`char-class`**: Builds and interns a sorted binary-searchable character
	class.

	*	`(char-class key) -> str`

*	**`csr-sort` / `csr-floor` / `csr-sort-top` / `csr-sort-bot` / `csr-cmp` / `csr-within`**:
	Multi-cursor geometric helpers.

*	**`csr-map-delete` / `csr-map-insert`**: Maps cursor positions across text
	mutations.

*	**`reflow`**: Reflows words across wrapped lines.

	*	`(reflow words line_width [indent tab_width]) -> lines`

## Task Pools, Pipelines, and Distributed Computing

Load balancing, parallel task execution, and child process pipelines.

*	**`Pipe`**: Spawns and manages an inter-task pipeline.

*	**`pipe-run`**: Executes a command pipeline and streams standard output to a
	callback.

	*	`(pipe-run cmdline [outfun])`

*	**`pipe-split`**: Parses a command line string into pipeline stages.

	*	`(pipe-split cmdline) -> ((mode cmd) ...)`

*	**`pipe-farm`**: Distributes job execution across a cluster of child
	workers.

	*	`(pipe-farm jobs [retry_timeout]) -> ((job result) ...)`

*	**`Farm` / `Global` / `Local`**: Distributed worker pool managers.

## Streams, Compression, and Archival Formats

Diffing, patch application, and compression codecs.

*	**`stream-diff`**: Generates a standard diff between two input streams.

	*	`(stream-diff a b c)`

*	**`stream-patch`**: Applies a diff to an input stream, writing the patched
	result.

	*	`(stream-patch a b c)`

*	**`huffman-compress` / `huffman-decompress`**: Adaptive Huffman coding.

	*	`(huffman-compress in_stream out_stream token_bits)`

	*	`(huffman-decompress in_stream out_stream token_bits)`

*	**`huffman-build-freq-map` / `huffman-write-codebook` / `huffman-read-codebook`**:
	Static Huffman model creation.

*	**`huffman-compress-static` / `huffman-decompress-static`**: Static Huffman
	coding.

*	**`rle-compress` / `rle-decompress`**: Run-Length Encoding codec.

	*	`(rle-compress in_stream out_stream [token_bits run_bits])`

	*	`(rle-decompress in_stream out_stream [token_bits run_bits max_tokens])`

*	**`lz4-compress` / `lz4-decompress`**: LZ4 Framed stream compression and
	decompression.

	*	`(lz4-compress in_stream out_stream [window_size])`

	*	`(lz4-decompress in_stream out_stream [window_size])`

*	**`lz4-encode` / `lz4-decode`**: High-performance LZ4 block encoder and
	decoder.

	*	`(lz4-encode ring_buf pos chunk hash_table) -> (comp pos)`

	*	`(lz4-decode ring_buf pos comp_chunk) -> pos`

*	**`lz4-read` / `lz4-write`**: Stream ring buffer I/O for LZ4 blocks.

	*	`(lz4-read buf pos stream in_len) -> pos`

	*	`(lz4-write buf pos stream out_len) -> pos`

## Command-Line Options Parser

*	**`options`**: Parses CLI argument flags from a `stdio` object.

	*	`(options stdio optlist) -> :nil | args`

*	**`opt-flag` / `opt-num` / `opt-str` / `opt-nums`**: Declarative option
	flag handlers.

	*	`(opt-flag 'opt_var)`

	*	`(opt-num 'opt_var)`

	*	`(opt-str 'opt_var)`

	*	`(opt-nums count 'opt_var)`

*	**`options-find` / `options-print` / `options-split`**: Option parser
	helpers.

## Date, Time, and Timezones

Calendar math, date formatting, and timezone lookups.

*	**`date`**: Returns current date and time components.

	*	`(date [seconds]) -> (second minute hour date month year week)`

*	**`encode-date` / `decode-date`**: Date string serialization and parsing.

	*	`(encode-date [td]) -> str`

	*	`(decode-date dts) -> (second minute hour date month year week)`

*	**`timezone-init` / `timezone-lookup`**: Timezone configuration.

	*	`(timezone-init tz_loc)`

	*	`(timezone-lookup prop val) -> tz_entry`

*	**`float-time`**: Returns the current time as fixed-point fractions.

	*	`(float-time) -> (seconds minutes hours)`

*	**`leapyear?`**: Leap year predicate.

	*	`(leapyear? year) -> :t | :nil`

*	**`days-in-month` / `days-in-year`**: Calendar interval calculations.

	*	`(days-in-month month year) -> days`

	*	`(days-in-year year) -> days`

*	**`day-of-the-week` / `month-of-the-year`**: Date component name lookups.

	*	`(day-of-the-week d) -> str`

	*	`(month-of-the-year m) -> str`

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

*	**`transfer`**: Transfers key-value pairs from a source to a destination map.

	*	`(transfer src_map dst_map [key val] ...) -> dst_map`

*	**`memoize`**: Evaluates and caches expressions in an `Fmap` or `Lmap`.

	*	`(memoize key form [num_buckets]) -> (eval form)`

*	**`tsort`**: Iterative topological sort using an explicit DFS work-stack.

	*	`(tsort roots dep_fnc) -> order`

*	**`tree-load` / `tree-save`**: Serializes and deserializes arbitrary
	collection trees to/from `.tre` format.

	*	`(tree-load stream) -> tree`

	*	`(tree-save stream tree [key_filters]) -> tree`

*	**`tree-type` / `tree-collection?` / `tree-decode` / `tree-encode` / `tree-make` / `tree-buckets`**:
	Tree serialization helpers.

## Binary Structures, Bitfields, and Enumerations

*	**`structure`**: Declares binary struct field offsets and types.

	*	`(structure name base [(type field ...)] ...)`

*	**`getf` / `setf`**: Accesses or mutates structure fields by offset metadata.

	*	`(getf obj field [offset]) -> value`

	*	`(setf obj field value [offset]) -> obj`

*	**`getf->` / `setf->`**: Batch struct field readers and writers.

	*	`(getf-> obj field|(field offset) ...) -> (val ...)`

	*	`(setf-> obj (field val [offset]) ...) -> obj`

*	**`enums`**: Declares sequential enumeration constants.

	*	`(enums name base [(enum field ...)] ...)`

*	**`bits`**: Declares bitmask constants.

	*	`(bits name base [(bit field ...)] ...)`

*	**`bits?`**: Checks if any specified bits are set in a bitmask.

	*	`(bits? val mask ...) -> :t | :nil`

*	**`bit-mask`**: Combines multiple bit masks into a single integer.

	*	`(bit-mask mask ...) -> val`

## Debugging and Profiling

Instrumentation hooks.

*	**`*stack_frame*`**: Global call-stack list populated when running under
	`lib/debug/frames.inc`.

## Compiler, Assembler, and Build System

Virtual Processor compilation pipeline, code generation, and make engine.

*	**`within-compile-env`**: Executes code inside an isolated build
	environment.

	*	`(within-compile-env lambda)`

*	**`include`**: Imports a module into the active compilation environment.

	*	`(include file)`

*	**`func-load` / `func-refs` / `func-obj-path`**: Object binary inspection.

	*	`(func-load name) -> (body links refs)`

	*	`(func-refs fobj) -> ([sym] ...)`

	*	`(func-obj-path sym) -> sym`

*	**`boot-image`**: Links compiled object files into a single boot image
	binary (`obj/<cpu>/<abi>/sys/boot_image`).

	*	`(boot-image [funcs abi cpu])`

*	**`make` / `compile` / `make-all` / `remake` / `remake-all` / `make-boot-all`**:
	Build system commands.

	*	`(make [files abi cpu])`

	*	`(compile files [abi cpu])`

	*	`(make-all [files abi cpu])`

	*	`(remake [files abi cpu])`

	*	`(remake-all [files abi cpu])`

	*	`(make-boot-all [abi cpu])`

*	**`make-platforms` / `make-all-platforms` / `remake-platforms` / `remake-all-platforms` / `remake-all-vp` / `make-app-platforms`**:
	Cross-platform build triggers.

	*	`(make-platforms [mode])`

	*	`(make-all-platforms [mode])`

	*	`(remake-platforms [mode])`

	*	`(remake-all-platforms [mode])`

	*	`(remake-all-vp [mode])`

	*	`(make-app-platforms [mode])`

*	**`make-test`**: Benchmarking tool for build times.

	*	`(make-test [iterations abi cpu])`

*	**`def-func` / `def-func-end`**: Declares a native VP function boundary.

	*	`(def-func name [align stack])`

	*	`(def-func-end)`

*	**`def-class` / `def-method`**: Declares class vtables and methods for the
	assembler.

	*	`(def-class class super &rest lines)`

	*	`(def-method class member [align])`

*	**`gen-vtable` / `gen-create` / `gen-type`**: Auto-generates standard VP
	class methods.

	*	`(gen-vtable class)`

	*	`(gen-create class [name])`

	*	`(gen-type class)`

*	**`entry` / `exit`**: Defines function register entry and exit contracts.

	*	`(entry class method in_regs)`

	*	`(exit class method out_regs)`

*	**`call` / `jump` / `s-call` / `s-jump` / `d-call` / `d-jump` / `r-call` / `r-jump` / `v-call` / `v-jump`**:
	Method calling conventions.

*	**`f-path` / `s-path` / `f-bind` / `s-bind` / `v-bind` / `d-bind`**: Symbol
	resolution and binding macros.

*	**`method-input` / `method-output` / `method-lookup`**: Compile-time
	signature introspection.

*	**`structure` / `vp-alloc` / `vp-free`**: A function's frame, a
	`(structure slot 0 ...)` of typed slots, made and freed on the stack.
	A slot is memory, as written: no pass keeps one in a register.

	*	`(structure slot 0 [(type field ...)] ...)`

	*	`(vp-alloc slot_size)` / `(vp-free slot_size)`

*	**`assign`**: Registers, memory and constants to registers, and a
	register to memory, in an order that is safe.

	*	`(assign [src] [dst])`

*	**`vp-rdef` / `vp-ddef` / `vp-fdef`**: Defines local VP integer, double and
	single register aliases.

	*	`(vp-rdef (alias ...) [regs])`

	*	`(vp-ddef (alias ...) [regs])`

	*	`(vp-fdef (alias ...) [regs])`

*	**`emit` / `emit-vp-code` / `emit-translate`**: VP machine instruction
	assembly and translation.

*	**`abort` / `assert`**: Compilation assertions and emergency task aborts.

	*	`(abort [msg])`

	*	`(assert condition [msg])`

## Clipboard Service

RPC interface for sharing text with the host and desktop clipboards.

*	**`clip-put-rpc`**: Copies text to the system clipboard service.

	*	`(clip-put-rpc str)`

*	**`clip-get-rpc`**: Reads text from the system clipboard service.

	*	`(clip-get-rpc) -> str`

## Lock Service

Cluster-wide distributed mutex lock service (`service/lock/app.inc`).

*	**`lock-claim-rpc`**: Acquires a cluster-wide named lock.

	*	`(lock-claim-rpc key [timeout_us])`

*	**`lock-release-rpc`**: Releases a cluster-wide named lock.

	*	`(lock-release-rpc key [timeout_us])`

## Audio Service

Audio playback daemon interface (`service/audio/app.inc`).

*	**`audio-add-rpc`**: Registers an audio sample file, returning a handle.

	*	`(audio-add-rpc file_path) -> handle`

*	**`audio-play-rpc`**: Starts audio sample playback, with an optional
	stereo pan from -255, full left, to 255, full right, default 0, centre,
	and a volume from 0, none, to 1, all of it, the default. Returns the
	voice it plays on, above 0, or 0 or less if none.

	*	`(audio-play-rpc handle [pan volume]) -> :nil | voice`

*	**`audio-change-rpc`**: Changes a voice as it plays: state 1 pauses
	it, 0 plays it on, -1 stops it; given a volume, its pan and volume are
	made those, so a sound fades and moves from side to side. -2 once the
	voice has ended.

	*	`(audio-change-rpc voice state [pan volume]) -> :nil | 0 | -2`

*	**`audio-remove-rpc`**: Unloads and releases an audio sample handle.

	*	`(audio-remove-rpc handle)`

The microphone and streams. What is heard, and what a stream plays, is 16
bit mono at `+audio_rate`, 16000 a second, the rate of a voice. The host
drivers do the device and the conversion, `src/host/mic.h` and
`src/host/mixer.h`; the SDL2 driver, on SDL_mixer, has neither and says so.
What is on another node can not be asked if it is still there, so a
listener says so again before `+audio_lease`, 5s, is out, and a stream not
written to for that long is closed. A desktop that is never seen,
`-hidden`, hears a tone of 440 a second and no device, for the tests,
`tests/release/test_audio_mic.lisp`. The `mic` command listens, says what it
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
	voice from far away. It starts once it has 60ms, and again so after it
	runs dry, so a late piece is not a gap. Up to 8 at once.

	*	`(audio-stream-open-rpc) -> :nil | handle`

*	**`audio-stream-write-rpc`**: The next of a stream, 16 bit mono samples.
	No answer, it is sent a piece every 20ms.

	*	`(audio-stream-write-rpc handle data)`

*	**`audio-stream-close-rpc`**: The stream stopped and forgotten.

	*	`(audio-stream-close-rpc handle)`

## Network Stack and Protocols

TCP socket daemon interface (`service/net/app.inc`), URI codec (`lib/net/url.inc`),
JSON interchange (`lib/net/json.inc`), and connection-pooled HTTP/1.1 client
(`lib/net/http.inc`).

*	**`net-service`**: Discovers the active network service daemon mailbox.

	*	`(net-service) -> netid | :nil`

*	**`net-open-rpc`**: Establishes a client TCP connection, returning connected
	in/out stream pair.

	*	`(net-open-rpc host port) -> (client_in client_out) | :nil`

*	**`net-listen-rpc`**: Binds a listening port and forwards incoming connection
	offers to an accept mailbox.

	*	`(net-listen-rpc port accept_mbox) -> listener_handle | :nil`

*	**`net-accept-rpc`**: Accepts an incoming connection offer, returning connected
	in/out stream pair.

	*	`(net-accept-rpc offer_msg) -> (client_in client_out) | :nil`

*	**`net-close-rpc`**: Closes a TCP connection pair by aborting the client stream.

	*	`(net-close-rpc (client_in client_out))`

*	**`net-link-rpc`**: Initiates a network link connection to a target host and
	port via the `@Net` daemon, falling back to a direct link child task.

	*	`(net-link-rpc target) -> status | :nil`

*	**`net-beacon-rpc`**: Starts or stops broadcasting UDP auto-discovery beacons
	on port 3334 advertising the server's TCP link port.

	*	`(net-beacon-rpc port) -> status | :nil`

*	**`net-discover-rpc`**: Enables UDP auto-discovery listening, joining any
	discovered cluster peers automatically.

	*	`(net-discover-rpc) -> status | :nil`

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

*	**`json-parse`**: Stack-based, non-recursive streaming JSON parser.

	*	`(json-parse str_or_stream) -> pmap | list | scalar`

*	**`json-stringify`**: Stack-based, non-recursive JSON serializer.

	*	`(json-stringify obj) -> str`

*	**`json-to-tre` / `json-from-tre`**: Symmetric conversion aliases for
	tree-processing pipelines.

	*	`(json-to-tre str_or_stream) -> pmap | list | scalar`

	*	`(json-from-tre obj) -> str`

*	**`http-request`**: Dispatches an HTTP/1.1 request with keep-alive connection
	pooling and framing detection.

	*	`(http-request method url [headers body dest_stream]) -> pmap | :nil`

*	**`http-get` / `http-post` / `http-head`**: Standard HTTP request methods.

	*	`(http-get url [headers dest_stream]) -> pmap | :nil`

	*	`(http-post url body [headers dest_stream]) -> pmap | :nil`

	*	`(http-head url [headers]) -> pmap | :nil`

*	**`http-body-str`**: Reads an entire response body stream into a string and
	rewinds the stream to the beginning.

	*	`(http-body-str resp) -> str`

*	**`http-read-headers`**: Parses HTTP header fields into a lowercase keyword `pmap`.

	*	`(http-read-headers in_stream) -> pmap`

*	**`http-read-body`**: Decodes chunked, length-delimited, or EOF-framed payload
	into a destination stream.

	*	`(http-read-body in_stream headers [dest_stream]) -> stream`

*	**`http-pool-clear`**: Closes and flushes all idle TCP sockets in the HTTP
	connection pool.

	*	`(http-pool-clear)`
