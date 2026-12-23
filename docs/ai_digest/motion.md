# Motion

`lib/motion/` is a 2D scene graph of vector figures that look after themselves.
It is for motion graphics, vector games and interactive lessons. The Motion
app, `apps/media/motion/`, plays films made with it, a story, a playground,
the build of one function from its source to a call of it, and a film of
`lib/physics` told by a world of its own, and
`tests/lib/motion/rostrum.lisp` runs them with no screen.

There is no timeline and no script of the whole. Each figure has its own small
rules, and what happens next comes of a rule ending or of two figures meeting.
A presentation is that with a story in it, a game is that with a player in it.

## The files

* `lib/motion/ease.inc`, how a change goes over its time.

* `lib/motion/morph.inc`, outlines from an SVG path or words, and one into another.

* `lib/motion/figure.inc`, a node of the tree, `Figure`.

* `lib/motion/comps.inc`, the components that change a figure.

* `lib/motion/rostrum.inc`, the top of the tree and the camera, `Rostrum`: the
  tick, what meets what, and the drawing.

* `lib/motion/chart.inc`, a line chart figure, `Chart`.

* `lib/motion/iframe.inc`, a scene written to a stream, and read from one.

## Films

A film is a file, its code: `name.mtn`, of `apps/media/motion/films/`, each
a button of the app by its name, or of the user's `films/` folder, opened
by the picker, which lists `.mtn` files alone. Its entry is named by its
file, `story.mtn` has `(story-new)`, and sets up the rostrum, `stage`; so
the films' names never meet, and `tests/lib/motion/rostrum` reads all four into one
task. One that has no end, played with and never sought, says so on its
stage, `:endless`, as Balls does. The tools take a `.mtn` as Lisp:
`check`, `forward`, `brackets`, `imports`, the Editor, and `@Source`.

The app's child reads the film its first job names, `(film-load)` of
`child.lisp`, into its task, and has that film only. An I-frame writes each
function a scene holds as its number among the functions of its task, so
the child that draws and its scout must each have read the one film,
before the first: the app starts a child afresh for another film. A film is
a program, run with the app's rights, as an app is: the picker keeps to
the films folders.

## A figure

```vdu
(import "lib/motion/rostrum.inc")

(defq stage (Rostrum 640 480) ball (Figure "ball"))
(. ball :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 20.0 20.0 (path)))))
(def ball :fig_fill 0xffe0a040 :fig_x 320.0 :fig_y 240.0)
(. ball :add (Tween :fig_x 500.0 1.5 (const ease-back)) (Rate :fig_rz 2.0))
(. stage :add_node ball)
```

and for each frame, by the seconds of the wall clock since the last:

```vdu
(. stage :advance dt)
(. canvas :fill +argb_black)
(. stage :draw canvas view)
(. canvas :swap +swap_write)
```

`view` is the 3x2 matrix from the picture to the canvas, `:nil` if they are the
same size.

A figure's attributes are properties, all `:fig_`, and a rostrum's own are
`:ros_`, so what an app keeps on a figure can't clash with them. Anything can
read them with `(get)`, and set them with `(def)`, with `:set_outline`,
`:set_width` and `:set_trim` for those a kept flattening depends on, and
`(. figure :set_place :fig_x x ...)` for where it is, once it has been on a tick.

As in the Whiteboard its matrix is made from these and kept, and made again only
if one has changed or its parent's world has. An inverse is made when something
needs one, nothing does yet.

| Attribute | What it is |
|---|---|
| `:fig_x :fig_y :fig_z` | Where its pivot is, in the space of its parent |
| `:fig_rx :fig_ry :fig_rz` | Turned about each axis, in radians |
| `:fig_sx :fig_sy` | Its size |
| `:fig_px :fig_py` | Its pivot, in its own space |
| `:fig_alpha` | How much it is seen, this and all under it |
| `:fig_fill :fig_stroke` | Colours, 0 for none |
| `:fig_width :fig_join :fig_cap1 :fig_cap2` | Of the stroke |
| `:fig_trim` | How much of each line of the stroke is drawn, 0.0 to 1.0 |
| `:fig_reveal` | How many of its lines are there, the first of them, 0.0 to 1.0: words come a letter at a time |
| `:fig_dash :fig_dash_phase` | Its stroke as dashes, `(on off)`, begun so far along, a phase that changes marches them |
| `:fig_glow :fig_glow_size` | A halo round it, a colour seen through, two layers to that size |
| `:fig_fill2` | A second colour its fill goes to, down it |
| `:fig_trail` | How many of the places it was are drawn after it, fainter the older |
| `:fig_rule` | How it is filled, `+winding_odd_even` unless it is said |
| `:fig_outline` | A list of `(closed path)`, as `(path-gen-paths)` gives |
| `:fig_kinds :fig_meets` | Bit masks, what it is and what it looks out for |
| `:fig_on_enter :fig_on_stay :fig_on_leave` | `(fnc this other)`, see below |
| `:fig_on_death` | `(fnc this)`, when it is taken out |

A group is a figure with figures under it, `(. parent :add_node child)`. The
tree has the method names of `Scene-node`, `lib/math/scene.inc`. A figure can
be moved to another parent at any moment, in its own turn too, to a group made
that moment or one to come. `(. figure :kill)` takes it out at the end of the
tick, and all under it.

## Components

Each has its turn each tick, a parent before its children. Any can fire a
routine when it is over, `(then figure comp)`, which can add components or
figures, or kill the figure.

A component is an env of its own, `(env 1)`, and a shared update routine, as in
`apps/games/onslaught/sprite.inc`. It is pushed for its turn, so what it keeps
are plain variables with no `raise` or `lower`, which only exist for its turn.
Timed against classes doing the same work, a Rate or a Tween is about 30% less,
and a whole tick of the demo's story about 2%, most of a tick is elsewhere.
A name is free of a prefix if nothing run in its turn can clash with it, and
what is run in it, an ease or a `Custom` routine, sees those names too.
From outside, `(def comp 'rate 4.0)`, which is how a wall turns a ball.

| Component | What it does |
|---|---|
| `(Tween key to secs [ease then wait])` | An attribute to a value. A number by its value, `:fig_fill` and `:fig_stroke` by each channel, `:fig_outline` by a morph |
| `(Wait secs [then])` | Nothing, then it is over |
| `(Rate key rate [accel secs then])` | So much a second, and that by so much a second |
| `(Wave key size period [phase secs then])` | Swings about what it was |
| `(Follow line secs [ease then wait])` | `:fig_x :fig_y` along a path |
| `(Points to secs [ease then wait])` | `:fig_outline` to one whose points are its own, each point straight to its place: a chart's line, a graph. Corners stay corners, a line with more points grows them from its last |
| `(Tie other keys [offset scale])` | Attributes taken from another figure, while it is there |
| `(Body world thing [scale ox oy])` | Where a thing of a world is, and turned as it tumbles, see A world |
| `(Cues comp ...)` | Each in turn, the cue list of the one figure |
| `(Custom fnc [then])` | `(fnc figure dt)` says `:t` to go on |
| `(Shake key size secs [then])` | Jolted about what it was, dying away, then back. On a group of all there is, a camera shake |
| `(Emit rate fnc [secs then])` | `(fnc figure)` so many times a second, sparks, bits of mail |

The eases are `ease-linear`, `ease-in` slow in and fast out, `ease-out` fast in
and slow out, `ease-in-out`, `ease-in3`, `ease-out3`, `ease-back`,
`ease-anticipate`, `ease-bounce` and `ease-elastic`. An ease is a function of
0.0 to 1.0, so any other is a function too.

## Meeting

A figure is met if it has `:fig_kinds` or `:fig_meets`, and looks out for those whose
kinds are in its meets. Each tick the boxes round them are swept along x, then
the boxes themselves are asked, then their polygons, by `(poly-hit?)`. A figure
with children has all of theirs as well as its own.

`:fig_on_enter` is fired when two come to touch, `:fig_on_stay` each tick they go on
touching, and `:fig_on_leave` when they part, each for a figure that looks out for
the other. It is asked in the picture as they are placed, with no focus, not in
3D: the focus is the camera's, how a scene is seen, and what a scene does is
the same whichever, so a scene sought to is the one that was seen.

A figure whose colour has no alpha, `0x00ffffff`, draws nothing and is met, a
wall or a zone that fires when something enters it. A pointer is a small figure
the app keeps moving, so a touch is a meeting like any other.

## Pseudo 3D

Each figure is flat, with a place in space. A `Rostrum` with a focus has a
camera looking down z at the middle of the picture, and things further off are
smaller. `:ros_by_depth` draws the furthest first, else it is the order of the tree,
and a figure added late is on top. Empty groups added first are layers: what
arrives late goes in the layer of its sort and stays under the layers above.

With no focus a tilted figure is only narrower. Whichever it is, a figure that
faces the camera, or any with no focus, is one matrix in native code,
`(mat3x2-vec2-mul)`. A figure tilted with a focus is a divide for each point in
Lisp, measured at about 17 times the cost for a line of big words.

## A chart

`(Chart width height title [invert fmt window step_fmt])`,
`lib/motion/chart.inc`, is a figure that holds a line chart: a frame, a title,
the range's words, the steps along the bottom and a zero line when nought is
in range. `(. chart :set series [span range name])` gives it its lines, each
`(id colour points [dim])`, points `((step value) ...)`. Each line goes to its
new shape by `(Points)`, a new step growing out of its last; the range fits
what is shown, or is given, so charts side by side read alike, `(chart-range
series [first])`; at most its window of steps is shown, the newest last; a
series not given again goes. Alone in a Rostrum of its size, `(. chart :draw
canvas dt)` draws it only when it has something new or is still easing.
Telemetry's training charts are three of them.

## Morphing

`(Morph from to)` pairs the lines of two outlines, the nearest first and a hole
with a hole if there is one. Each pair is made the same number of points evenly
along its length and turned to start where the two lie closest. A line with no
partner grows out of a point or shrinks into one. That is done once, it is a few
ms for a line of words, and each frame after it is a sum over arrays in native
code. `(Tween :fig_outline to ...)` does all of it. An outline whose points
are its own, a chart's line, wants `(Points to ...)` instead: a morph spreads
the points along the line, so a corner slides along it and kinks midway.

Outlines come from `(outline-svg d)`, `(outline-text text font size)` and
`(outline-centred outline)`. Code comes from `(outline-mono text font size)`,
set in cells as a Vdu sets it, 9/16 of the font's height wide with each
glyph in the middle of its cell: a font keeps its glyphs by their ink, so a
monospaced one lines up in columns only so, and a space is an empty cell.

## Effects

A halo is `(path-glow paths radii join)` of `gui/path/lisp.inc`, which the
Opcodes demo draws with too: what a figure fills, or its stroke if it fills
nothing, stroked round at each radius and filled by the none zero rule, the
widest first. It is kept while the figure's flattening is the one it was
made from. A second fill colour is drawn in bands of rows, the canvas
clipped to each in turn and put back after. A trail is the figure drawn at
the places it was, with no halo. Dashes are cut from each line by
`(outline-dashes)` and stroked one by one.

Each costs a draw or more: a halo two, a graded fill 16, a trail one for
each place. They are for the few figures that are the point of a moment.

## Steps, and seeking

A rostrum goes on in steps of `+ros_step`, a sixtieth of a second.
`(:advance secs)` takes as many as the wall clock owes, times
`:ros_speed`, and keeps the rest for the next, so a scene is the same
however fast it is drawn. `(:tick dt)` is one step. `(:random n)` is the
rostrum's own random numbers, from the seed it was made with,
`(Rostrum width height focus seed)`, and a figure is numbered by when the
rostrum first comes to it. So a scene made again from its seed and gone on
by as many steps is the same scene, as long as it takes its random
numbers from the rostrum and nothing from the wall clock. `Shake` jolts by
two fast waves of its own time, not at random.

`(:copy)` makes all of a rostrum anew, each figure, its components and what
the scene keeps on them, referring to each other as they did: the copy
goes on as the rostrum would have, and the rostrum is not changed by it.
It shares what is never changed in place, code and outlines, and makes
anew every array of numbers, which a world changes in place, one array
two things hold one array in the copy. A
weak link a component keeps, Tie's, is still to what it was. The Build
scene, 307 figures at its most, copies in 17 ms on an M4.

The Motion app seeks so, in a child, `apps/media/motion/child.lisp`, a farm
of one on another node of the machine that holds the scene and draws each
frame on the app's canvas, whose pixels are shared, as
`docs/ai_digest/render_farm.md` has it. The child keeps a copy of the scene
every 5 seconds of it, as it first comes to them, playing or seeking, an
I-frame. A seek is a frame with
a step to go to: the child goes on from where it is if that is between the
I-frame before the point and the point, else from a copy of that I-frame, a
step at a time, the node's other tasks having a turn every few ms, and
draws where it lands. It leaves a seek when another job comes, the bar
dragged on. The scene and its I-frames are a cache: a child started again
makes them anew from the seed, the same scene. Another child, on the node
the kernel finds least busy, runs the scene from its seed to its end with no
picture for its length, which the bar takes when it is known. The whole
Build scene, near 3 minutes, steps through in 0.5 s on an M4, and in about
11 s on the emulator.

## How fast

On one node of an M4, against 16.6 ms for a frame at 60 a second. Drawing of small
figures is the least of it, a tick is all Lisp.

| | Tick | Draw |
|---|---|---|
| 200 small figures that collide | 1.8 ms | 0.3 ms |
| 500 | 6.5 ms | 0.6 ms |
| 1000 | 20 ms | 1.3 ms |
| 200 see through circles of radius 60, at 1280x960 | | 16 ms |

There is no farm of children. The Whiteboard draws in stripes for its thousands
of shapes, `lib/cwb/stripes.inc`, and if a scene here ever needs it, what a figure
draws comes only from its attributes.

## A window that keeps its shape

```vdu
(def *window* :aspect_view *picture* :aspect (list 640 480))
```

As the window is dragged the view stays that shape, `(window-aspect)` in
`gui/window/lisp.inc`. The app remakes its canvas on `+event_layout`.

## A world

A scene can have a world, a `Physics` of `lib/physics/world.inc`,
`docs/lisp/physics.md`, kept on the rostrum as `:ros_world`. It goes on a
step at the start of each tick, by the tick's own time, before any figure
has its turn, so a figure reads where its thing is now:

```vdu
(def stage :ros_world (Physics (doubles (n2d 640) (n2d 480) +double_0) (n2d 64)))
(defq ball (. (get :ros_world stage) :add :ball place (list :sphere (n2d 12)) :drift vel))
(. figure :add (Body (get :ros_world stage) ball))
```

`(Body world thing [scale ox oy])` puts a figure where its thing is, times
scale and plus ox and oy, and turns it about z as the thing tumbles. It
is over when the thing goes. A thing's number is used again for the next
made, so a figure left to fade where its thing went is told first, `(def
body 'thing :nil)`. What two things do as they meet is the world's
handlers, a sense's pull is the world's, its fixed walls are the world's:
nothing of the scene moves a thing itself.

The world is part of the scene: a copy copies it, and an I-frame writes
it, its Mover and Collide made again by their classes, every array one
object however many hold it and every number its bits. So a scene with a
world is the same each time from its seed, and a seek into it from a copy
or an I-frame is the scene its steps make, to the bit. Its handlers, like
any function a scene holds, take their random numbers from the rostrum.

The Physics film, `apps/media/motion/films/physics.mtn`, is one: balls
that drift and bounce, the grid's cells of one lit, a hit, rocks and
crates with their baked bounds and the boxes the grid files them by,
stars in balls met only as their outlines touch, a narrow test of the
scene's own, `(poly-hit?)`, a handler of two kinds, a star whose sense
pulls dust round it, a radar whose sense keeps what is in it, a beam cast
to the first thing it meets, an eye's field and the things in it, and a
static world of walls fixed and let go of.

## With the Whiteboard

Not joined up yet. A figure's outline is what `(cwb-outline)` gives of a shape,
and a component is data, so a `.cwb` document could name its components in its
reserved `:script` key and run on a rostrum. That is what `docs/ai_digest/whiteboard.md`
keeps the key for.

## What is not done

* A children's farm, see above.

* A native divide for tilted figures with a focus, if a scene needs it.

* A figure's collision polygons are those it draws, there is no separate hull.
