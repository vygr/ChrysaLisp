# One Farm for the CPU and the GPU

An app that draws a picture, or works out a lot of numbers, can do it on the
nodes of the CPU or on the GPU, and has a button to say which. There is one
way to do that, and this is it. Sections 1 to 3 are the model, section 4 the
kinds of job, and section 5 the library that has it all, which an app holds:
no app writes a farm of its own. Fifteen apps are on it: Surface, Raymarch,
Eyes, Mandelbrot, Digits, Canvas, Bubbles, Opcodes, Mesh, Flight, the
Network Map, Drive, Water, Space and Motion.

What it stands on is in other documents, and they are worth having read:

* `task_farming.md`, the farm classes, and `lib/task/jobs.inc`, the queue of
  jobs on top of them.

* `shader_language.md`, the shaders and kernels the children run, and their
  back ends.

* `neural_networks.md`, for what Digits farms.

## 1. The one model

The work is cut into jobs. A job is a message. A farm of child tasks does the
jobs, each child drawing its part straight onto the app's pixels, and sends
back a short answer. The app counts the answers, and when the last is in the
frame is whole.

* **On the CPU it is a farm of many.** A child on each node of the machine,
  each given a part of the frame: a tile, a strip, a square.

* **On the GPU it is a farm of one.** One child, given the whole frame as its
  one job. It has the GPU work it out, a pixel a thread, and reads the result
  onto the same pixels.

Nothing else differs. It is the same `Jobs` object, the same job message, the
same answer, the same two mailboxes, the same timeout and the same restart of
a child that has gone. The button changes which child the farm is made of and
how many jobs a frame is cut into, and that is all it changes:

```vdu
(def this :kind :gpu :jobs (Jobs +shader_shade_child
	(elem-get mboxes +rt_mbox_task) (elem-get mboxes +rt_mbox_reply) 1 :here))
(def this :kind :cpu :ready :t :jobs (Jobs +shader_tile_child
	(elem-get mboxes +rt_mbox_task) (elem-get mboxes +rt_mbox_reply)
	(list +max_int 1 1) :t))
```

That is from `Render-shade` in `lib/gpu/render_farm.inc`. The first is one
child, `:here` on this node, the whole frame given to it. The second is a
herd, a child for each node of this machine. The herd's children are given
`:t` for `away`, of which more below.

Why only the one way:

* **The GPU is not a special place.** A child has the GPU of its own node,
  `lib/gpu/compute.inc`, not the GUI's. So the GPU's child can be on any node
  of the machine, as a CPU child can, and the app's own task never waits on a
  GPU.

* **An app is written once.** Its loop reads a task mailbox and a reply
  mailbox and does not know which kind of child is answering. A host with no
  GPU, or a shader the GPU can not take, is a child that answers "I could
  not", and the app makes the other farm.

* **What is true of a farm is true of both.** A child that dies is started
  again and its job given out again. A child that is slow is not waited for
  for ever. Neither was written twice.

## 2. The life of a farm

A farm lasts while its work goes on, and no longer.

### It is made when work starts

`(Jobs path task_mbox reply_mbox [size away])` starts the children at once.
`path` is the child's file. `size` says how many:

* A number is that many children, on any of the nodes. `1` is the GPU's.

* A list, `(herd_max [herd_init herd_growth])`, is a herd on the nodes of
  this machine only, those that can reach its shared memory. `(list +max_int
  1 1)` is a child a node.

With `away` the children are kept off the app's own node, if the machine has
another. A child's job is one long call of native code with no task switch in
it, and on the app's node that would hold up the app itself, and the GUI if
it is there too.

An `away` of `:here` is the other way about, the children are kept on the
app's own node. It is for a GPU child that draws triangles: its work is a
frame handed to the GPU and a wait that gives way, and on the node that has
the GUI it can draw where the frame is shown, see below.

An app keeps its farm in a name that is `:nil` when there is none, and makes
it when the first job is to go:

```vdu
(defun farm-start ()
	(unless jobs
		(setq jobs (Jobs ...))))
```

### Jobs go in, answers come out

`(. jobs :add (list job ...))` puts jobs on the queue, and every child with
nothing to do is given one. The app's loop passes on what comes to its two
mailboxes:

* `(. jobs :launched msg)`, a child has started, and is given a job.

* `(. jobs :answered msg)`, a job is done. It gives how many are still out,
  and that child its next job. At 0 the frame is whole. It gives `:nil` for
  an answer that is to be left alone, from a child that has since been
  started again.

A job starts with a `+job`, the key of its child and where the answer goes,
which the farm fills in. An answer starts with a `+job_reply`, that key. What
follows each is the app's own.

### Shaders built before they are wanted

The first frame that draws with a pair of shaders waits till the GPU's
driver has built it, tenths of a second for one it has not met: a halt in
the middle of play if that is the first shot, or the look of the next level.
So an app lists every pair it will ever draw with, once its render is made,
and they are built while its name is up, by `(hold-on?)`, as its farm makes
the rest. How many are to go is said under the name, by the app's timer
while the render is busy with them, `(app-frame-rate)`:

```vdu
(hold-ready (cat (list rock_files buoy_files +bolt_files)
	(hold-culled :none +puff_files)
	(hold-culled :front ship_sun_files)))
```

A pair is built for the one cull, so one drawn with a cull of its own, or in
a pass with another than the render's, says so. The render's own pair and
that of the sub-frames' mean are added. `(. render :ready pairs)` is what does
it: each pair draws a triangle of no size into a target nothing reads,
four at once for each node of the machine, each built on a thread of the
host's: all of Worlds' 62, new to the driver, in about a second. The child
is kept at work till the name goes, one with nothing to do ends and its pairs
with it.

### A child that has gone, or is too long

A timer in the app's loop calls `(. jobs :refresh timeout)`. Any child that
has died, or has had its job longer than the timeout, is started again, and
its job goes back on the queue. The timeout is patience, not a rate: a tile
is quick and 5 seconds is plenty, the GPU's first frame waits for its kernel
to be built and is given 30. A child given its job again is given twice as
long, so a patience too short is a try or two, never a loop.

The GPU's first frame is waited for a second, `:gpu_warm`. If it is still
out then the GPU's shader is not ready, a driver may take 20 seconds to
build one the first time, on the Pi. The GPU's farm is set aside on
mailboxes of its own and goes on with that, and the frames are the CPU's,
the farm or here, as in CPU mode. When the GPU answers the frame it was
given it is the farm again, and the CPU's is let go of; one that says it
has no GPU leaves the frames the CPU's. `Render-shade` and `Render-tris` do
it, `Render-work`'s answers are the app's and it does not.

A 3D app does not want that: its scene by the nodes is a picture a second. From
`(hold-ready)` its render is `:gpu_only`, `:parks` off: its frames are the GPU's
or there are none, and with no GPU `(hold-on?)` says so and is never done. The first is waited for however long the shaders
take, and a frame the GPU gives none of, its texture just gone as the window is
sized say, is asked of it again a tenth of a second on, the app's next or the
same one. `(. render :how)` says how many it has given none of, one after
another. An app with a button for the nodes, Loom, puts `:gpu_only` back to
`:nil` after `(hold-ready)`.

The other way, from the GPU to the CPU, the CPU's farm is made and its
children have to build their shaders and fetch the meshes, seconds, and
till then the frames were drawn here, in the app's own task, one node and
slow. `Render-tris` has the GPU's farm, if it has drawn, set aside on the
same mailboxes as above and go on drawing them till the CPU's children say
they are ready, then let go of, `:standbys`. Its frame is `:standby_out`,
not `:out`, which is the CPU's farm's alone: their word that they are ready
comes to the same mailbox as their answers, and is told from them by there
being none of theirs out. When they say they are ready the frame on show
is the GPU's, its edges smoothed by the samples its targets take, so the
last frame is given again, to them: what stays on show is the CPU's, though
an app that is still gives no more. Back to the GPU before then and it is
the farm again at once, its child warm. Chris, 2026-11-24, of Flight: "That is much
better switching ! Seams allmost faster". A mailbox set aside is the same
mailbox: the farm and its children are not touched, only the slot of the
render's list it is read from.

A child goes of its own accord when it has had nothing to do for a while, 5
seconds in the library's children, `(job-child timeout fn)`. It says so as it
goes, and a job that was sent to it as it went is put back on the queue, not
lost. None is started in its place till there is a job for it, and `(. jobs
:size)` is how many the farm's work is for, those gone among them, so a frame
is cut in as many strips as before.

Two more words a child can say, for the app to pass on:

* `(. jobs :cannot msg)`, this child can not do the work where it is. Its
  job goes back, its node is not asked again while the farm lasts, and
  another node gets the child.

* `(. jobs :failed msg)`, the job went wrong. It is not given out again, and
  its child is started again.

### It is let go of when work stops

```vdu
(defun farm-close ()
	(setq jobs (jobs-end jobs select +select_task +select_reply)))
```

`(jobs-end jobs select task_idx reply_idx)` tells every child to go, and
puts a new mailbox in each of the two places of `select` the farm had. It
gives `:nil`, for the name. An app calls it:

* when the other farm is to take over, the button was pressed, or the GPU's
  child said it could not;

* when the work has stopped, the picture stands still, the film is made, the
  training is paused;

* as it closes.

It is not kept over a pause. A child with nothing to do goes by itself, and
there is no telling which have, so a farm kept idle is a farm half gone. The
next work makes a new one.

### Nothing late comes in

A mailbox that has been let go of takes no mail. So after `jobs-end` an
answer to the old farm goes nowhere, and the app has nothing to look at to
see whether an answer is stale: if it arrived, it is of this farm.

The same is used within a farm's life. `(. jobs :reply_to new_mbox)` empties
the queue and has answers come to a new mailbox from now on, the children
left as they are. Mandelbrot does it when the palette is changed, or the view
sent home, under a picture that is still out: what was asked for is no longer
wanted, and is never heard.

### An answer drives the next job

The next frame is started when the last answer of this one comes in, in the
reply branch of the loop, not on the next tick of a timer:

```vdu
(when (= out 0)
	(. *canvas* :swap +swap_write)
	(start-frame))
```

A frame that takes 2 ms is followed at once by the next, and one that takes
200 ms is not asked for again while it is still out. The timer is for the
farm's patience, for showing what there is so far of a slow frame, and for
the app's own clock. It does not pace the work.

## 3. Where the pixels go

A child does not send its pixels back. It draws them where they are to be.

### The app's canvas is in shared memory

```vdu
(defq shared_canvas (canvas-shared +width +height 1))
...
(ui-element *canvas* (ifn shared_canvas (Canvas +width +height)))
```

`(canvas-shared width height scale)` is a canvas whose pixels are in memory
that every node of the machine can reach, `:nil` if the host has none.
`(canvas-key canvas)` is the key of them, 0 if they are the canvas's own. The
key goes in every job.

An app whose canvas is only ever shown, every frame of it a render's, the
app never drawing on its pixels nor reading them, makes it with no pixmap at
all, `(Canvas width height scale +canvas_flag_free)`. A `Render-tris` or
`Render-shade` given one draws the GPU's frames straight into a texture, as
always, and the frames of the nodes, or of the app's own task, on pixels of
its own, shared, made only while such frames are drawn, each swapped to a
texture and given to the canvas when it is whole. Drive, Flight, Space and
Water make theirs so. A canvas with a pixmap keeps it: the render draws the
nodes' frames on it, and the app may read it or draw on it.

### A child attaches by the key

```vdu
(defq held (list))
...
(defq pixmap (pixmap-attach held width height canvas_key))
```

`(pixmap-attach held width height key)`, and `(canvas-attach held width
height scale key)` for a child that draws with the canvas's own calls, find
the pixels the once and keep them in `held`, a list of the child's. They give
`:nil` if the key is 0 or the pixels can not be reached, from another machine
say.

A CPU child then draws its part of the frame straight onto them, and its
answer is a few bytes: the job's key, and what it drew.

### The GPU's child reads its frame onto them

The GPU works the frame out into a buffer of its own, and the child reads
that back. Given the pixmap's block, the read goes straight into the shared
pixels, with no str made and no copy after:

```vdu
(defq block (pixmap-buf pixmap))
(gpu-read out_buf 0 (* n +int_size) block (* y row))
```

That is from `lib/gpu/shade_child.lisp`. So a GPU frame costs one copy, from
the GPU's memory to the pixels, and then the app shows them.

### Or the GPU draws where the frame is shown

A frame that is read back is copied from the GPU, and copied to it again to
be shown. On the node that has the GUI neither is needed: the GPU of that
node is the GUI's own, so a child there can draw straight into a texture the
GUI shows. The child of a frame of triangles does, `lib/gpu/tris.inc`, and
the child of a pixel shader, `lib/gpu/shade.inc`, when its tile is all of the
frame. The frame names the texture, `(canvas-target canvas)`, and a child
that is on the node the frame came from draws into it; one that is not, or
is refused, draws to a target of its own, or runs its kernel, and reads back.
It finds which for itself, and its answer says, so an app is written the one
way.

The child answers when the GPU is done with the frame, not when it was
handed over. So the answer that drives the next frame gives a slow GPU no
more than it can do, and the desktop, drawn by the same GPU, is not kept
waiting behind frames that have piled up.

A GPU can not be stopped part way through a draw, as native code can be at
a `(task-slice)`. So a frame of a pixel shader is given to it some rows at
a time, each waited for, and the desktop has its turn between: the place a
GPU frame can be let go of is the edge of a strip. The child times each
strip and sizes the next to about 12ms of the GPU. A fast GPU takes all of
a frame as the one draw; a Raspberry Pi 4 takes Surface's a dozen rows at a
time, and the mouse stays live, where a frame as one draw held the GPU, and
the pointer, for half a second. Nothing of a part frame is seen, the strips
go to the canvas that is not on show.

A strip leaves the rest of the texture as it was, so nothing is cleared
first, and a pixel the shader leaves clear has to be drawn clear: the pair
of such a frame is flat, `(shader-gpu-pair vertex pixel :nil :t)`, and its
pixel shader does not throw a clear pixel away as that of a pair with a
depth buffer does.

A flat pair is one sample a pixel, where one with a depth buffer has four, for
the edges of its triangles. The pixel shader is to be run once a pixel all the
same, but a long one may not be: Voxel's, once it had grown, took 17.4 ms with
four samples on an M4 and 3.7 flat, the one shorter by some lines 4.3 with
four. So a frame that is all a pixel shader is drawn flat, and it is timed in
the kind of draw the app uses.

The texture drawn into is of a canvas that is not on show. When the frame is
whole the two canvases exchange their textures, `(. canvas :exchange that)`:
what is shown is never a frame part drawn, nor a texture nothing has been
drawn into yet.

### The app shows them

When the last answer is in, `(. *canvas* :swap +swap_write)`. An app whose
CPU frame is slow can swap on a timer as well, to show it filling in.

### When the pixels can not be shared

A child that could not reach the pixels sends them after its answer, and the
app puts them on the canvas. The library's tile job has it built in,
`(shader-tile-show canvas msg)`, and the app calls that on every answer
whether or not there are pixels with it. It is slower, and it is right: a
host with no shared memory still draws.

The strips of triangles have no such way back. A child that can not reach
the pixels says so in its answer, and the app draws the frames in its own
task from then on.

### Pictures a child reads from

A texture is shared the same way, the one copy of it on the machine however
many children read it. `(shader-strip-picture canvas)`, `lib/gpu/tris.inc`,
gives a loaded picture's pixels in shared memory, and `(shader-strip-texture
canvas)` names it for a job by its key and size.

### Buffers a child reads from

An array a pixel shader reads, `(defbuffer name :int :read)`, is a `:buf`, `(buf
size)`, shared as a picture is. A draw has it after its pictures, as a list
of it and its generation, and `(shader-strip-buffer buf gen)` names it for a
job:

```vdu
(. render :frame (list (list 0 vvals pvals (list picture (list grid 0) (list pool gen)))))
```

The CPU's children read it where it is. The GPU's child has a copy on the GPU,
and copies all of it again when the generation is one it has not seen. So
what is in it is changed only when no frame is out, `(. render :busy)`, and
the generation is one more each time. A copy no frame has named for ten
seconds is let go of, so a buffer that grows is a new `:buf` and the old one dropped.
A draw that names one that can not be found, or fewer than its shader reads, is
not drawn.

A GPU's child that can make no pair of a draw's own files, a host from before
buffers say, answers that it drew nothing, and the CPU has the frames, but for a
3D app, above.
`(Render-shade)` takes no shader that reads buffers, its inputs are all a tile's
job carries.

## 4. The kinds of job in use

### A tile of a pixel shader

`lib/gpu/tile.inc` and `lib/gpu/shade.inc`. The job is a tile of the frame,
the path of a shader file, and the block of its inputs:

```vdu
(shader-tile file inputs x y x1 y1 width height shared [target])
```

The CPU's child, `+shader_tile_child`, has the shader as native code and
shades the tile. The GPU's, `+shader_shade_child`, has it as a kernel and
runs it over the tile's pixels, or, given a target on the node that has the
GUI, draws it there, section 3. It is the same job to both, and an app needs
no child of its own. `(Render-shade)` holds it: Surface, Raymarch and Eyes.

A CPU frame is cut into tiles of a few rows each, a GPU frame is the one
tile, all of it.

### A kernel of the app's own

Mandelbrot has two children of its own, `child.lisp` and `gpu.lisp`, because
its work is not a pixel shader: a kernel with a buffer, the palette, and on
the CPU a way of leaving out the inside of the set. The job is its own
structure, `+rect`, a square of the picture and where in the set it is, and
the answer says what was drawn. The model is the same, and its two children
are the place to look for how to write one, `apps/science/mandelbrot/`. The
app holds a `(Render-work)` of them.

### Strips of triangles

`lib/gpu/tris.inc`. The job is the rows of a strip of the frame and a list of
draws, each a mesh by its number, the inputs of the vertex and the pixel
shader, and its textures:

```vdu
(shader-strip vfile pfile ask shared width height y y1 cull draws [target fill_argb])
```

A job does not carry the meshes. A child that has not got one asks the app
for it, the once, at a mailbox the app gives, and the app answers with
`(shader-mesh-send msg verts)`. So a frame is a few small messages however
big the meshes are. Each child has a depth buffer of its own, for just its
rows, and fills its rows first with `fill_argb`, the color the frame is
cleared to, `:clear` of the render. A strip slow to answer is given to
another child, and its own may have drawn it already: filled first, a strip
drawn twice is the same, where a translucent thing was laid over itself.

For the GPU's child, draws one after another with the very same inputs,
pictures, files and cull, that differ only in their mesh and its kept
instances, are sent as the first of them and its run, the numbers of the
others, `more` of its head. So keep such draws together, and give them the
one list of inputs: a thousand of them cost little more than one.

A draw can have a pair of shader files of its own, for a scene whose
things are not all drawn alike, the last of a draw, `sfiles`. Both children
build each pair the once and keep it. A job with no rows is how an app has its
children fetch their meshes before the first frame, and it draws the frames
itself till they have answered.

The GPU's child is the same job to a farm of one on the app's node,
`+shader_tris_gpu_child`, the whole frame its strip. It has each pair, mesh
and picture on the GPU, and draws where the frame is shown or reads it back,
as above.

The GPU and the child work at once. On Metal, which draws what one queue is
given in order, each pass of a frame is given to the GPU as it is unpacked,
none waited for, and only the frame itself waits, for the frame before to be
over. On Vulkan each pass, and the frame, is given once what was out before
it is over, and while it draws the child unpacks and packs the next: what a
pass drew is there for those after it whatever a driver orders between
command buffers, the Pi's orders none. `(in-turn)` of the child is that
choice.
A frame drawn where it is shown is answered once given, not once drawn, so
the app makes its next as the GPU draws this one, and that is given only
once this is over: no more than one frame is out. A frame read back is
answered once its pixels are. On the M4, Drive at its top rungs, 70 frames
a second with no cap became 86.

A frame that keeps the GPU long is the exception. The GUI is drawn by the same
GPU, behind all it has been given, and its node stands still in the host till
it is shown. So once the child has waited over 25 ms for the GPU in a frame,
the next of as many passes is given a piece at a time, each waited for by its
ticket: the rows of a flat pass that take some 12 ms, or a pass with a depth
buffer whole. Chess, four passes of 12 ms, held the GUI's node over 8 ms 291
times in 22 seconds on the M4, and 7 so.

An app has none of this in it. It holds a `(Render-tris canvas vfile
pfile)`, `lib/gpu/render_farm.inc`, tells it its meshes, and gives it a
frame; Flight, Mesh and the Network Map do:

```vdu
(defq render (Render-tris *canvas* vfile pfile :t))
(. render :mesh 0 verts)
...
(bind '(idx msg) (. render :read select +select_timer))
(cond
	((not idx))
	((= idx +select_main)
		...
		(. render :mode (if gpu_button :gpu :cpu)))
	(:t ;the timer
		(unless (. render :busy)
			(. render :frame (list (list 0 vvals pvals (list picture)))))
		(. render :tick)
		(. *status* :set_text (. render :how))))
...
(. render :close)
```

`(:read)` reads the render's mail with the app's own and deals with it.
`(:frame)` is a frame, by the GPU, by the nodes, or in the app's own task
when neither can be, and `(:busy)` says while one is out. `(:mode)` is the
button, and gives back what the render can do. `(:how)` is a line of status.
An app whose scene is another library's gives the render that library's
meshes and its own way of drawing a frame here, `:mesh_fn` and `:here_fn`,
and its draws with the blocks already made, as Mesh does.

A window that is sized is told its new size many times a second. An app
does not make a canvas at each: it keeps the size that is wanted, makes a
canvas of it when the next frame is to be given, `(. render :canvas
canvas)`, and puts that on show when the frame of it is whole, the old one
staying till then. Mesh and the Network Map do.

### A batch of numbers

Digits trains a network. Each child of its CPU farm is given some of the
samples of a batch, and sums their gradients into its own part of a block.
Its GPU farm of one is given the whole batch, a step or a check, and runs
the model's kernels on it, `lib/nn/gpu.inc`. The data, the model's numbers
and the gradients are in shared memory, a `:buf` each by its key, as pixels
are for a picture, so a job is small and an answer is small.
`neural_networks.md` has it. Its farms are a `(Render-work)`'s with no
canvas, the work is not a picture.

### A picture by a farm, with no GPU side

Canvas, Bubbles and Opcodes draw by a farm of CPU children or in their own
task, to show the one against the other. They have the farm's life, the
shared canvas and the answer that drives the next frame, and no GPU child:
a `(Render-work)` with the one child each.

## 5. The library an app holds

`lib/gpu/render_farm.inc`. An app writes none of sections 2 and 3. It holds
a render, which has the farm and its life, the mailboxes, the way the pixels
go, and what is done when a child can not do its work. There are three
kinds, and what they share is the class `Render`:

* `(. render :read select before)` reads the render's mail with the app's
  own. It gives `(idx msg)`, the app's mailbox and its mail, or `:nil` for
  `idx` when the mail was the render's, and is dealt with. The render's
  mailboxes are read as if they were in `select` before the one of index
  `before`: an app names its first timer there, so a timer that is always
  due does not leave them unread.

* `(. render :busy)` is `:t` while a frame is out. No more is given till it
  is not.

* `(. render :mode [mode])` is how frames are drawn, `:gpu` or `:cpu`, and
  with a mode asks for it. It gives back what the render has, and the button
  is set from that: a node with no GPU stays on the CPU, and so does one
  whose child could not have the shader.

* `(. render :tick)`, from the app's timer, starts again a child that has
  gone or is too long, and lets the farm go when no frame has been given for
  a while.

* `(. render :canvas canvas)` is another canvas from the next frame, one of
  another size. `(. render :drop)` is the frame that is out not waited for,
  the view it was of has gone. `(. render :stop)` lets the farm go now, and
  `(. render :close)` is for the end.

* `(. render :how)` is a line of status: what drew the last frame, and how
  long it took.

* A `Render-tris` has three of its own: `(. render :gpu?)` is `:t` when the
  next frame is the GPU's, the only one that draws passes; `(. render
  :size)` is a frame's width and height in pixels; and `(. render :files)`
  the render's own two shader files.

### Count The Draws

What a frame costs the app is how many draws it is, not how much is drawn: each is
Lisp in the app, to pack its inputs, and Lisp again in the GPU's child, on the same
node. Robots' battle ground was a draw for each square, each tile and each part of
each robot, 2,039 a frame, and 9 frames a second; as instances it is some 250, and
the app's part of drawing went from 20 ms to 4, 2026-12-27. So:

* What differs from one thing to the next, its place, its paint, the lamps by it,
  `(lamps-row)`, goes in its instance, `(definstance)`, and not in the inputs. The
  inputs are what is the same for all of the frame.

* What does not move is a mesh of instances made the once. Things each of a mesh of
  their own, a ground's squares, are one draw with a run, `(mesh inst run)`.

* A vertex and an instance have 16 attrs between them, as the host has them.

### Sub-frames

`lib/gpu/sub_frames.inc` smooths all of a frame the GPU draws, not only
the edges of things: `(sub-frames-frame render draws passes n frame mesh)`
gives the frame as `n` passes after `passes`, each all of the scene moved a
part of a pixel round the pixel's middle, the ring turned half a step on
odd frames, and a draw of `frames_mean.shader` over the square `mesh`,
`(sub-frames-mesh render mesh)`, their mean. The draws are those of the
frame, their blocks made or not, each named the render's files. With `n`
of one, or a frame not the GPU's, it is `(. render :frame draws passes)`.
A GPU ladder has three rungs of them on top, `(sub-frames-rung rung)` the
count, `(sub-frames-past rung)` the app's own rung under them, and
`(sub-frames-status render n)` says `, AA n` for a line of status. A frame
drawn by the CPU, the nodes or the app, is never smoothed. Drive, Flight,
Space, Water and Mesh draw with it.

What a job says twice it sends once. The instances its draws carry
themselves, a thing that moves, go in one table after its files, each list
of them the once however many draws have it, in the frame and in each map of
its light, and the child makes the one mesh of them. A draw that is the one
before it but for its mesh and its instances is its head alone, `same`, 56
bytes, where its blocks were some 1 KB. Armour's jobs of some 400 draws went
from 406 KB to 169 and the child's unpacking from 3.2 ms to 1.6.

A run of a draw, `(mesh inst run)`, that is the same bytes as one of the last two
seconds is not looked up again, `(run-of)`, so an app that keeps the run of its ground
pays for it the once. And the host puts all the small meshes of a frame, the
instances of what moves, on the GPU in one command buffer out of one transfer
buffer, just before the draw that wants them, `src/host/gpu_sdl3.cpp`. The child's
frame of Robots' full battle, 270 draws, 120 of them with instances of their own,
and 712 of a run, went from 6.8 ms to 3.6 on an M4, 2026-12-27. The GPU was never what
that frame waited for: time the child before the GPU has the blame.

The scene is sent the once. A pass is `(name width height cull draws
[jitter])`: the first sub-frame has the draws, those after `:same`, the
draws of the pass before, and each its jitter, `(dx dy)` in pixels, x right
and y up. The child unpacks and packs the draws the once, and gives the one
frame to the GPU for each sub-frame with its jitter in the frame's head,
`(gpu-frame-jitter)`: the GPU moves its viewport so, all of the scene
whatever the app's view, and a pixel shader is told it, `(jitter)`, for a
picture of the frame's own pixels. A sun's map is read where the place is,
as `lib/gpu/shaders/shadows.shader` does, which the jitter has moved by
as much as the pixel covers, so the steps of the map along a shade's edge
are smoothed too, near or far; moved again by `(jitter)`, a third of a
texel each sub-frame, a near shade's edge stepped as the sub-frames turned. On an M4, Drive at its top rungs,
AA 4, with no cap: 86 frames a second to 110, the child unpacking a
quarter of the draws.

An app changes the whole picture before it is shown by an `over`, the last of
`(sub-frames-frame render draws passes n frame mesh [over])`, `(files pvals
pictures draws)`: the mean is drawn by its pixel shader in place of
`frames_mean.shader`, for one sub-frame or more, with textures for the four and
then for its own pictures, and floats `second third fourth`, 1 for each counted;
then its draws, over that, which no other shader reads. Fleet's bends all of
the frame round its black hole, `hole_frame.shader`. Only the GPU's frame has
it: without, the draws are given as they are.

A pass culls as the render's frame does, `(get :cull render)`: a pass
given none draws the backs of what is see through, and they show. Each
pass's picture is as the frame would be, the target clear at first and
each draw laid over it, its colour times its alpha, so the mean is of all
four of a pixel's numbers. It leaves its colour as it was before its alpha
is multiplied in, as every pixel shader's colour leaves multiplied by its
alpha: given the mean as it is, the alpha is in it twice and what is see
through is darker. Where nothing was drawn the alpha is 0, no pixel is
drawn, and the app's backdrop is seen.

### Particles

`lib/gpu/particles.inc` is many small pieces thrown out, all of a kind the
one draw however many there are: each piece an instance, `(definstance)`,
of its kind's mesh, and `lib/gpu/shaders/particle_vertex.shader`,
`+particle_vertex`, moves it from where, how fast and when it was thrown,
pulled by a `gravity` if the draw gives one. The app only adds pieces and
lets them go.

* `(Particles meshes life)`: a kind for each mesh number, each piece lasting
  `life` seconds. `(. parts :add kind born pieces)` adds pieces born at
  `born`, seconds, no sooner than the last; `(. parts :trim seconds
  [upto])` lets go of those older than `life`, and of the oldest more while
  there are more than `upto`; `(. parts :draws seconds vvals pvals pictures
  files)` trims and gives a draw for each kind that has any, `((mesh
  pieces) vvals pvals pictures files)`, `seconds` and `life` put before the
  app's `vvals`; `:count` and `:clear`.

* `(particle-piece from vel axis spin size born)`, a piece's 12 numbers:
  where from, its velocity, its spin's unit axis, radians a second, its
  size, and when born.

* `(particle-trail out from to gone seconds dt apart most size [drift
  spread least])`, the one emitter of a trail: the puffs a thing leaves in
  a step of `dt`, gone from a place to another, one each time it has gone
  `apart` since the last, `gone` how far it had gone since the last as the
  step began, so they lie `apart` apart all along its way at any frame
  rate, no more than `most` a step. It gives how far the thing has gone
  since the last, for the next step: what a thing keeps of its trail, 0
  when new. Each is born as it was there, its axis the way it went, thrown
  its own way as fast as `drift` at most, its size from 1 less half of
  `spread` to 1 more of it, as given. None, and `gone` as it was, if it
  went no further than `least` a second, or if no time has gone, a game
  held, so none pile on one place. A missile's exhaust, `(arc-trail)`, a
  fighter's engine, a spark's embers.

* `(grain-vals sun_light pillars_light)`, the values of `puff_lit.shader`
  for grains of rock in the light of a sun and a glow, Space's and
  Trench's.

* Five shapes, each a mesh for `(. render :mesh id mesh +particle_vertex)`:
  `(particle-shard-mesh)`, a thin triangle tumbling about its axis, its
  size its scale, its three corners made exact by the vertex shader, a
  unit from its middle and a third of a turn apart; `(particle-streak-mesh)`, a box drawn out along its way,
  square to the line from the eye, its size its width, `long` long and
  shorter as it fades; `(particle-speck-mesh)`, a square facing the eye,
  along `right` and `up`, its size its half width; `(particle-puff-mesh)`,
  a shard's triangle facing the eye, and `(particle-disc-mesh)`, one square
  to its axis, the way a motor went, so stacked along a trail they fill it
  seen from the side and are round seen from behind, each one face drawn
  with no cull, `:none` to `(:draws)`, its size the circle the triangle
  holds. A streak's, speck's, puff's or disc's width is no less than
  `pixels` pixels, `pixel` how wide one is a metre off. A world that
  wraps, `wrap` how wide each way, has a piece where it is nearest the
  `eye`.

* The pixel shader is the app's, to light the pieces its own way. It reads
  the varyings `place`, `facing`, `local`, the corner of the mesh, `fade`, 1
  new to 0 gone, `shade`, the piece's own from 0 to 1, and `form`, 0 a
  shard, 1 a streak, 2 a speck, 3 a disc, 4 a puff.

* `+particle_puff_lit`, `lib/gpu/shaders/puff_lit.shader`, is the pixel
  shader of puffs and discs: dust, smoke, a canopy's leaves, embers, a
  blast's fire and a motor's exhaust, each the circle limit of a shard,
  `rounded` 0.5, its edge feathered over `soft`, 0.35 if not given. Its
  `colour` glows of itself, or with `lit` 1 is lit by the day, `sun`,
  `daylight` and `above`, each piece its own shade; `most` is how much of
  what is behind it it hides at its middle when new, and it fades as it
  grows old. Seen through.

* A shard's edge, `lib/gpu/shaders/spark.shader`: `(shard-edge p
  rounded)`, how far `local` is outside the triangle with its corners
  rounded, 0 none to 0.5 its in circle, a disc; `(shard-cover p rounded
  soft)`, the alpha of its pixel, 1 inside and 0 outside, thrown away, and
  going from 1 to 0 over `soft` of the edge. So one shard of two triangles
  is any shape from a triangle to a soft disc. Armour's `spark_lit.shader`
  and Trench's `debris_lit.shader` take `rounded`, 0.3, and `soft`, 0, as
  inputs, each draw its own if it gives them. A soft edge writes depth, so
  over another shard it may show a fringe by the order they are drawn.

Trench's debris is its shards and sparks, lit as its metal and glowing as
its bolts, 1000 pieces two draws where they were 1000; Space's grains are
specks, a spray 64, all of them one draw where a spray was one, placed
round the field as it wraps. `tests/lib/gpu/particles.lisp` places each
shape by the vertex shader on the CPU.

### Bolts, missiles and their light

`lib/gpu/bolts.inc` is what a game's guns fire, Trench's made the library's:
glowing streaks, white hot at the head, and missiles, white hot at the tail.
Either flies straight, or lobbed on an arc. What they hit is the app's.

* `(bolt-verts [sides])` is a bolt's mesh, a box, or of any number of
  sides, 3 a triangle, 6 a hexagon; `(missile-verts [sides])` a missile's,
  six sided if not asked. Each is given with the first of `+bolt_files`,
  its shaders, or of `+bolt_reversed_files` in a frame whose depth is
  reversed.

* `(bolt-draw mesh lens eye at way wide long colour files [angle tip])` is
  the draw of one, its head at a place, going along a unit way. With no
  `angle` a side of it is square to the eye; with one it is turned about
  its way by that, so one rifled spins, its angle a rate by its age,
  clockwise seen from behind for more than 0 and the other way for less.
  `tip` is where it is white hot: 1 its head, -1 its tail, a motor, 0
  nowhere.

* `(bolt-glow mesh lens eye at way wide long colour files [most])` is the
  glow about one, of `(glow-verts)` and `+glow_files`, or
  `+glow_reversed_files`: a flat strip facing the eye along the line the
  bolt is seen as, a capsule round it, as far past the bolt's edge as the
  bolt is wide as it is drawn, so as big as the bolt at any distance and
  round about one seen end on, seen through, so drawn after what is not,
  `bolt_glow.shader`. Its colour hides 0.6 of what is behind
  it at the bolt's edge, or `most`, fading out to its edges and ends, so a
  bolt's edges are soft, with no pass over the whole frame. Armour's bolts
  and missiles have one, Trench's bolts and bombs.

* `(arc-to from to speed [pull far])` is the flight from a place to another,
  `(vel took)`, how fast it is launched and how long it takes: straight, or if
  given `pull`, a velocity a second, lobbed, pulled so all its way and landing
  there; faster beyond `far` so one sent a long way is not lobbed too high.
  `(arc-at from vel pull t)` is where it is after `t` seconds, `(arc-vel vel
  pull t)` how fast it goes, `pull` `:nil` if straight, `(lead-at at vel from
  speed [far])` where to send one at what is somewhere, going so fast, to meet
  it there, and `(arc-trail out from vel pull t dt gone seconds long apart
  most size)` the discs of exhaust its motor leaves in the last `dt`,
  `(particle-trail)`
  from where its tail was to where it is, the arc of a frame the line
  between its ends to the eye, pieces for a `Particles`. `(bolt-coming? eye
  at way)` is whether one comes toward the eye: its trail then is behind it,
  so its glow is drawn after the trails, and one going away's before.

* `+puff_files`, `+puff_reversed_files` draw them, and an engine's puffs, a
  burst of fire's, `puff_lit.shader`: their colour `colour`, `most` how much
  of what is behind one it hides. Draw them after the sky: what is seen
  through leaves no depth, so a sky drawn after it covers it.

`lib/gpu/lights.inc` is the light of what comes and goes, bolts, motors and
flashes, on all an app draws, the nearest eight. `(light-of eye at bright
colour)` is a light, `(lights-near lights n)` the nearest n of a list, none
as many as short, and `(lights-vals eight)` the inputs. The app's pixel
shader has those, as an imported file has none, imports
`lib/gpu/shaders/lights.shader`, and adds `(lights-four ...)` twice to the
light a place has, as its head says. An app takes the nearest of each sort,
so a blast far off is lit however many bolts fly near.
`tests/lib/gpu/bolts.lisp`.

Lamps that stay are lit another way. A lamp is `(at reach colour)`, there is
none of its light past its reach, and `(lamps-vals lamps at)` is the four
nearest a place, for `lib/gpu/shaders/lamps.shader`. Each mesh that does not move
is given its own the once, so any number of them light a town, and as none is
cut off short of its reach one mesh meets the next with no seam: keep what is
drawn in pieces small for how far a lamp goes. Robots' courses are lit so.

### The shade of the light

`lib/gpu/shadows.inc`, `(Shadows maps [most own_texels own_soft own_casts
own_each])`, is the shade of a light far off, the sun's or the moon's, all of it: no app
fits a map to the view, says a bias, or reads a map of its own. What a map is,
how it is read and when it is drawn again is settled there the once.

```vdu
(Shadows (list
	(shadow-map "sun" 610d :deep 1500d :ahead 0.48d :every :due)
	(shadow-map "cars" 40d :texels 2048 :ahead 0.45d :casts 2)) 1 2048)

(. shadows :own key mid halves [must])
(. shadows :wide name wide)
(. shadows :frame render way eye forward sides)
(. shadows :passes draws_fn)
(. shadows :vals [key])
(. shadows :pictures [key])
```

* A map of the world, `(shadow-map name wide ...)`, is so wide, so many
  `:texels` across and so `:deep` along the light, its middle `:ahead` of the
  eye, so little of it is spent behind. It is drawn `:every` frame, one frame
  in so many, or when it is `:due`: the eye has gone on or looked round, the
  light has turned a seventh of a degree, three seconds have gone, or `(.
  shadows :stale name)`. It moves by whole pixels,
  so the shade of what is still does not crawl. `:floor` lays it on the floor
  of the world, for a board in a light that goes round, and `(. shadows :wide
  name wide)` has it as wide as an eye that backs off wants.

* `:casts` says which of the app's casters it holds, by bits of the app's own.
  Maps of the same casters are one layer, the sharpest read first and eased
  to the next over its edge; layers of others are laid over each other. So
  what stands still can be on a wide map drawn now and then, and what moves on
  a small one drawn each frame.

* An object that is to have a map of its own asks for it each frame, `(:own)`,
  the middle of a box and its three half ways, the longest first. That is all
  there is to do for a thing whose shade crawls, or is too coarse. The map goes
  and turns with the object, its pixels always at the same places of it, and is
  fitted to what the view sees of the box: what shades a place in sight is
  straight along the light from it, so the part in sight, seen from the light,
  is all it has to hold. Ground put in the box has the shade on it as sharp.

* There is room for so many of them, `most`, the biggest in the view first,
  and for any that `must`. One that is to have a map waits till the one to
  lose its own has eased out of it.

* With `own_each` only so many of them, the biggest, and any that `must`, are
  drawn every frame, and of the rest one a frame, by turns, each of its whole
  object and going along with it meanwhile: a fleet of ships has one each so.

* `draws_fn`, `(vals near casts key)`, gives the draws of what casts into one
  map: `vals` are their inputs, `(shadow-box? near lo hi)` is whether a box is on
  it. Each thing that casts has a vertex shader that imports
  `lib/gpu/shaders/shadow_cast.shader`, and is drawn with
  `lib/gpu/shaders/shadow_depth.shader`.

* A pixel shader imports `lib/gpu/shaders/shadows.shader`, first of all, and
  asks `(shadows-reach place facing way)`, how much of the light gets to a
  place. Its draw has `(:vals)` among its inputs and `(:pictures)` before its
  own pictures; the draw of an object with its own map says its key. No vertex
  shader knows of it.

* A land brought to another shape as the eye nears it is on a map as it was
  from where the eye was then, `(. shadows :drawn_from name)`: its place is
  worked out from there, and handed to the pixel shader.

* `(:rungs)` and `(:rung n)` are for the app's ladder, `lib/gpu/detail.inc`:
  the maps not drawn each frame less often, then half as many objects with
  their own, then those alone that must, then half the pixels.

An edge is read by `:soft`, `lib/gpu/shadow_kinds.inc`, a pixel wide, three, or
dithered, the one if it is not said: four reads, turned by chance at each pixel
and on with each sub-frame, which are as soft as the sixteen of three.

A face is not in its own shade however low the light: a place is looked up so
many of the map's pixels out from it as the read reaches, by how far it leans,
and no other bias is needed. What had been taken for a want of bias was the
mean of four samples of a depth that is packed in a colour, `(defexact)` of
the shader language: with it the map's depth may be as great as is wanted.

The Lisp of it is 10 microseconds a frame on an M4, and some 20 more for each
object with its own. What an app gathers to cast is 440 of Fleet's 8900 a
frame, 50 of Armour's 2300 and 6 of Trench's 1800 (2027-01-01), so none of it
is VP but `(shadow-box?)`, asked of each thing for each map, 22 nanoseconds. `tests/lib/gpu/shadows.lisp` draws a scene of what goes
wrong and asks every pixel's shade of a line to the light too.

### Fires left burning

`lib/gpu/fires.inc` is the flames of what was hit. `(Fires mesh most)` holds
at most so many, all one draw, each an upright square turned to the eye by
`fire_vertex.shader`, its flames noise moved by the time, `fire_lit.shader`.
The mesh is `(particle-speck-mesh)`, given with the first of `+fire_files`,
or of `+fire_reversed_files` in a frame whose depth is reversed.

* `(. fires :add at extent life seconds key [vel])` lights one, so big,
  on what the app's `key` says, on the ground, `:ground`, or, `key`
  `:nil`, a spark thrown at `vel` that sets a fire going where it lands.
  Each is a `+fire`, `(at extent born life own key vel lit gone)`, the app
  reading what it needs of one by those names, `(enum-bind +fire fire
  born)`.

* `(. fires :step seconds dt where under)` moves them. `(where key)` is
  where what one is on is now and if that is at rest, `(at rests)`, `:nil`
  if it is gone; `(under at)` is what one falling has come down on, `(at
  key)`, `:nil` if nothing yet. A fire catches as what it is on rests, and
  moving or falling is a spark, so no flame is seen in the air.

* `(. fires :embers)` is what the last step's sparks left behind them, by
  `(particle-trail)`, pieces
  for a `Particles` drawn by `+puff_files`.

* `(. fires :smoke seconds dt rate)` is what smoke they gave off in the last
  `dt`, each `rate` puffs a second, pieces for a `Particles` whose `gravity`
  is the wind's pull.

* `(. fires :draws seconds lens eye files)` is the draw of them, after the
  sky, and `(. fires :lights seconds eye bright far)` their lights,
  flickering, for `(lights-near)`.

* `(. fires :douse at r)` puts out those near a place, `(:clear)` all.

`tests/lib/gpu/fires.lisp`.

### A pixel shader over a frame

`(Render-shade canvas file [lines])`. A frame is the inputs of the shader, a
list of `(name value)`. All of an app:

```vdu
(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")

(enums +event +event_size
	(enum mode))

(enums +select 0
	(enum main timer))

(defq +shader_file (cat *app_root* "my.shader") +width 600 +height 600
	+timer_rate (/ 1000000 60) select :nil render :nil given 0
	shared_canvas (canvas-shared +width +height 1))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Mine" (+sym_close) +event_close)
	(. (ui-radio-bar *mode* ("CPU" "GPU") (:font :font_body)) :connect +event_mode)
	(ui-element *canvas* (ifn shared_canvas (Canvas +width +height))))

(defun next-frame ()
	(. render :frame (frame-values (setq given (pii-time)))))

(defun mode-show ()
	(. *mode* :set_selected (if (eql (. render :mode) :gpu) 1 0)))

(defun main ()
	(setq select (task-mboxes +select_size) render (Render-shade *canvas* +shader_file))
	(.-> *canvas* (:fill +argb_black) (:swap +swap_write))
	(. *window* :open)
	(mode-show)
	(next-frame)
	(mail-timeout (elem-get select +select_timer) +timer_rate 0)
	(defq id :t)
	(while id
		(bind '(idx msg) (. render :read select +select_timer))
		(cond
			((not idx)
				;the render's mail: a frame that took a tick or more drives the next
				(and (not (. render :busy)) (>= (- (pii-time) given) +timer_rate) (next-frame)))
			((= idx +select_main)
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						(setq id :nil))
					((= id +event_mode)
						(. render :mode (if (= (. *mode* :get_selected) 1) :gpu :cpu))
						(mode-show))
					((. *window* :event msg))))
			(:t ;the timer, a frame a tick if the last is drawn
				(mail-timeout (elem-get select +select_timer) +timer_rate 0)
				(unless (. render :busy) (next-frame))
				(. render :tick))))
	(. render :close)
	(. *window* :close))
```

A frame of the nodes is shown when it is whole. `(def render :partial :t)`
shows it as far as it has got, twice a second, for a picture that stands
still while it fills in, as a frame of Raymarch's film does; of a picture
that moves that would be two frames mixed.

`(frame-values)` is the app's own, the inputs of its shader for this frame.
`apps/demos/surface/app.lisp` is the whole of one.

What to see in it:

* There is no farm in it, no child, and no mailbox but the app's own two.
  The app never touches the GPU, and does not ask if there is one.

* A frame is given from two places: the timer, a frame a tick, and the
  render's mail, when a frame that took longer than a tick is whole. An
  answer drives the next, nothing waits for a tick.

* The button asks, and is set from what the render says.

Two properties change how it draws. `(def render :direct :nil)` has every
frame's pixels on the canvas, read back, the same to the bit whatever drew
them, for an app that keeps them: Raymarch writes a film. `(def render :farm
:nil)` has a frame the GPU does not draw drawn in the app's own task, for a
small picture drawn now and then that is not worth a child a node: Eyes.
`(:frame)` then gives `:t`, the frame is whole and shown, where it gives
`:nil` for one that is out.

### Triangles

`(Render-tris canvas vfile pfile [cull])`, section 4 has its use: the meshes
told to it, a frame a list of draws. Flight is the whole of one, a draw a
pair of its own, Mesh one whose scene is another library's. It culls, a
triangle that faces away is left out, as every mesh is wound so it can be;
`:front` culls those that face us, `:none` none. A pass's cull is its own.
`:flat` is for a picture that is all a pixel shader's, a square over all of it:
it culls none, and has no depth and one sample a pixel, so what is drawn last
is what is seen. A pass is flat if its own cull says so. Voxel's is.

A draw is `(id vvals pvals [pictures [(vfile pfile) [cull]]])`, its own
pair if it is not drawn with the render's, and its own cull if not the
render's: `:none` for an open mesh whose every triangle is seen, a beam's
tube, Water's weeds and its ray, its inputs packed by that pair's
shaders, by the GPU, the farm and here alike, each pair read the once,
`(:pair)`. A mesh drawn by another vertex shader is told with it, `(. render
:mesh id verts vfile)`, as its vertices are counted by that shader's attrs.
Flight's frame is the land by the render's pair, and a sky, two triangles
of corners by a pair of its own at the back of the depth, given after what
hides it, so it is worked out only where it is seen.

Draws are drawn in the order given, and no more: the render sorts nothing,
the app knows its layers. What hides first, the land, the rocks; then what
is behind them all, the sky; last what is seen through or adds light, the
clouds, the glows, which do not hide. It is worth it where the GPU is what
limits: Flight on the Pi at the detail it runs, its sky first, 51 ms a
frame, after the land, 45. A GPU of tiles does not leave out for us what
is hidden: a pair that blends and throws a clear pixel away, every pair
here, is shaded in the order it comes, and one made opaque, no blend and
nothing thrown away, measured the same on the M4 and the Pi, so is not.

Draws one after another that have the very same lists of inputs, and pair,
as the one before are packed the once: a thing in many meshes, the tiles of
Flight's land, of which only those in sight are drawn, is given the one
`vvals` and the one `pvals` for all of them. Lists not the very same, of the
same names, are packed from the block before, only the values that are not
the same, `(shader-repack)`: Space's rocks share the view and the eye and
pack only their own. The last block of each pair of a list of draws is kept,
so draws that go by turns from pair to pair are packed so too. A draw is not free, though, the child gives the GPU
each by itself: Flight's coarse land is the one mesh.

An app gives its next frame when the last comes back, `(:read)` with no
`idx`, if that took a tick of its timer or more, and leaves a faster one to
the tick: one that gives a frame only on a tick draws every other tick when
a frame takes a little over one.

### Children of the app's own

`(Render-work canvas child [gpu_child])`, when the library's children do not
fit. The farm, its life and its mail are the render's still; what a frame is
the app says, in properties:

```vdu
(setq render (Render-work *canvas* (cat *app_root* "child.lisp")))
(def render :jobs_fn (const frame-jobs) :here_fn (const frame-here)
	:reply_fn (const part-done))
```

* `:jobs_fn`, `(lambda (kind count ready))`, gives the jobs of a frame for a
  farm of that kind, `:cpu` or `:gpu`, of `count` children. With `ready` it
  gives the jobs that ask the children if they are ready, each a job of
  nothing, or `:nil` if they need not be asked. Till they have all answered
  the frames are drawn in the app's task.

* `:here_fn`, `(lambda (canvas))`, draws a frame in the app's own task. The
  render shows it.

* `:reply_fn`, `(lambda (msg))`, is given each answer of a frame, for what
  the app keeps of it.

* `:cannot_fn`, `(lambda (msg))`, is asked of an answer before it is
  counted, and says `:t` if the child could not do its job where it is. The
  GPU's child has no GPU after all, and the CPU has the frames from there;
  or a child of the CPU's could not, and its job goes to another node.

* `:launched_fn`, `(lambda (kind msg))`, is told of each child as it starts.

* `:herd` is how many children the nodes have, as `(Jobs)` takes it, `:away`
  keeps them off the app's node, `:send_back` is children that send the
  pixels they could not reach, `:patience` and `:gpu_patience` how long a
  child is waited for, and `:idle` how long with no frame before the farm is
  let go of, `:nil` for an app that does that itself, with `(:stop)`.

The modes are `:cpu`, `:gpu` if there is a `gpu_child`, and `:here`, the
app's own task. `(. render :frame)` gives `:t` for a frame drawn here, whole
and shown, and `:nil` for one that is out. Mandelbrot is one with a GPU
child, a child that can not, and a view that moves under a frame that is
out, `(:drop)`.

### A canvas drawn a slice of the rows each

`(Render-rows canvas child status frame_fn draw_fn what_fn)` of
`lib/gpu/render_rows.inc`, for an app that draws with `Canvas`. It is a
`Render-work` that has the jobs, the readiness and the line of status of its
own. Bubbles, Canvas and Opcodes are three of them, and all an app says is:

* `(frame_fn) -> str`, what the frame of the moment is of, a structure or a run
  of them. It is asked once a frame, and goes out with each slice.

* `(draw_fn canvas frame y y1) -> num`, the rows from y up to y1 of that frame
  drawn, and how many things it drew. It is in a file the child has too.

* `(what_fn) -> str`, what is drawn, for the status, "450 bubbles".

```vdu
(setq render (Render-rows *canvas* (cat *app_root* "child.lisp") *status*
	(const scene-now) (const scene-draw) (lambda () (cat (str (shape-count)) " shapes"))))
```

The child is one line, `(rows-child width height (const scene-draw))`. The
canvas is `(rows-canvas width height)`, its pixels shared if they can be. From
the timer `(. render :next)` gives a frame, if the last is not still `(:busy)`.
`(. render :nodes on)` has the nodes draw, or the one task, and says which it is:
it is the one task on a host with no shared memory, and the status says so.

Work that is not a picture has no canvas, `(Render-work :nil child
gpu_child)`, and gives its jobs themselves, `(. render :frame work)`:
nothing is shown, and `(:busy)` says when all are answered. Digits does.

A function given to a render runs inside the render's method, and names are
found where a function is called from. So it must not `(setq)` a name the
method has for itself, `out`, `jobs`, `gpu`, `fn`, `mode`, `farm`: it would
set the method's. Give it names of the app's own, or have it only keep the
answer, and look at it after `(:read)`, as Digits does.

### A child

A child of the app's own, when the library's two do not fit, is a file with a
`main` that is all `(job-child timeout fn)`:

```vdu
(import "gui/pixmap/lisp.inc")
(import "lib/task/jobs.inc")

;the pixels of the app's canvas, (pixmap-attach)
(defq held (list))

(defun work (msg mbox)
	;the job, done, and its answer, which starts with the job's key
	(defq pixmap (pixmap-attach held (getf msg +my_job_width) (getf msg +my_job_height)
			(getf msg +my_job_shared)))
	...
	(mail-send (getf msg +job_reply)
		(setf-> (str-alloc +my_reply_size)
			(+job_reply_key (getf msg +job_key))
			(+my_reply_drawn (if pixmap 1 0)))))

(defun main ()
	(job-child 5000000 work))
```

Its job and its answer are structures of the app's, that start where the
farm's end:

```vdu
(structure +my_job +job_size
	(uint x y x1 y1 width height)
	(long shared))

(structure +my_reply +job_reply_size
	(uint drawn))
```

`lib/gpu/tile_child.lisp` and `lib/gpu/shade_child.lisp` are the two to read,
a CPU child and a GPU child of the same job.

### The farm by hand

Sections 2 and 3 are what the library does, and what an app that can not use
it would have to do: a `Jobs` of each kind, `(jobs-end)` at every change of
farm, a new reply mailbox for what is no longer wanted, the next frame from
the answer, the canvas in shared memory. `lib/gpu/render_farm.inc` is the
place to read it done, each kind's `(:frame)` and `(:mail)`.
