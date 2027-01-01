# Low Water

`Low Water`, in the games, is a sector of Anthony Green's game of that name,
`github.com/atgreen/low-water`, walked: the Filter Hall, of its Intake
Station. It is not a port of it. Nothing of that game's program is here or
is run: its maps, its words and its music are data, fetched from his project
the first time, and what is seen is our own, made of `lib/mesh`, lit by
`lib/gpu` and walked on `lib/physics`.

## What is in it

*	The sector as its map has it: its walls, its ceilings of two heights,
	its walkway, its pools, its crates, the way in, the control, the gate
	and the way out, a tile of the map three metres.

*	What stands in it, ours: pipes along a wall with a collar at each join,
	ribs, kerbs and girders, rails where a walkway ends, lamps hung on
	rods, a cabinet with a screen, and round hatches with a wheel.

*	The gate, shut till the control is worked, then going up. The lamps
	behind it light nothing before it till it is open, nor does one get
	by.

*	The words of it, in the status bar: what is to be done, what a control
	near says it does, and the log of a terminal if the sector has one.

*	Its music, the recording for when nothing hunts, over and over.

What is not in it: its machines, its weapons and its other sectors.

## Using it

*	W A S D or the arrows walk, the arrows to the side turn, and the mouse
	dragged over the picture looks about.

*	E, or a click, works what is near: the control, or the hatch once the
	gate is open, which begins the sector again.

*	The toolbar: what draws it, the nodes or the GPU, and the music, on or
	off.

*	The window's max and min buttons: 640 by 360, 960 by 540 and 1280 by 720.

What draws it, the music and the size are kept in the user's
`low_water.tre`. One Low Water on the system: launched again, none.

## What is fetched

Two files of one commit of his project, by its number, so they never change
under us: `src/game.lisp`, 117KB, its maps and words, and
`assets/music/mission-exploration.wav`, 8MB, once the sector is there to be
walked. Each is kept in the tree's `downloads/low_water/`, under another name
till it is whole and its SHA-256 is the one `fetch.inc` has, the first as a
`.txt`, as it is not a source file of this tree. Neither is in
this tree, as his project is under the GPL 3 and ours is not. If the
maps do not come the status bar says why, and a click tries again; if the
music does not, the sector is walked without.

`game.lisp` is Common Lisp, and is read as text: `source.inc` goes through it
for the calls that make a sector and takes the strings, numbers and lists
they are given. Nothing of it is evaluated, nor read by `(read)`.

## How it is made

`apps/games/low_water/`:

*	`app.lisp`: one of it on the system, else none; `app_impl.lisp`: the
	window, the eye, what is worked, and the frame.

*	`fetch.inc` and `fetch_child.lisp`: the files, and the child of a farm
	of one that fetches them.

*	`source.inc`: the sectors in the text of `game.lisp`.

*	`plan.inc`: a sector laid out: the height of each tile's floor and
	ceiling, and the tiles of what is in it, its lamps placed by us.

*	`walk.inc`: the sector as boxes of a world of `lib/physics`,
	`docs/lisp/physics.md`, and the walker a ball in it. A box is of a type
	by how high its top is, and the ball meets only those too high to step
	onto from where it stands, so stairs are climbed and a walkway's side
	is a wall. The gate is boxes taken out of the world as it opens.

*	`bake.inc` and `bake_child.lisp`: what is drawn, a mesh of each block
	of two tiles by two, and the gate's door one of its own. Kept in
	`cache/low_water/`, so it is made the once.

*	`kinds.inc`: what a face is of, for the bake and the shaders.

*	`sector_vertex.shader` and `sector_lit.shader`: wet concrete with a seam
	round each slab and a mark where the water stood, tread plate, painted
	and bare steel, rust, ripples, and the damp.

*	`score.inc`: the music, a voice of the host's that goes round.

Each block is lit by the four lamps nearest it of those that are seen from
one of its tiles, a ray each through the walker's world, worked out as the
sector starts and as the gate opens. A block out of view is passed over.

## Tests

`tests/apps/games/low_water/`: `plan.lisp`, a sector read and laid out;
`walk.lisp`, walls, stairs, the gate and what is seen past it; `bake.lisp`,
the door closed and every face the right way round. They are of a map of our
own, `rooms.txt`, so nothing is fetched to run them.
