# Loom

`Loom`, in the games, plays the levels of a game of the WAD kind in an
engine of our own. It is not a port of any game: it reads a WAD, the one file
such a game's levels, pictures and sounds are kept in, bakes each level into
what the GPU draws, and draws it through shaders of ChrysaLisp's own
language, or on the nodes of the machine where there is no GPU, the same
picture. It is a framework for games of that kind, as Drive is for driving
games: what is built on it is the author's.

## What is in it

*	The levels: every one of a WAD, its walls, floors, ceilings and sky, as
	the map has them, each texture where its line pegs it.

*	The light of them: each pixel an index of the WAD's palette, made darker
	by the WAD's own maps of the palette, as its sector's light and how far
	off it is say, so it is banded as the levels were made to be seen. A
	sector whose special says so goes dark now and then, blinks quickly or
	slowly, or glows, down to the darkest light round it.

*	Pictures that move: nukage, water, lava and slime, falls and fires, each
	a turn of pictures the WAD has, shown in turn; and a wall whose line
	says so has its texture slide along it.

*	Their things: what stands about, what lies, what hangs, what may be
	picked up and what moves, each a picture stood up facing the eye, the
	one of the way it is seen from, those that move standing breathing,
	torches and keys and the rest going round their pictures. What stands
	in the way is not walked through, and what may be picked up is, walked
	over, with its sound. What moves, shot, falls with its cry, frame by
	frame, and lies where it fell, in the way no longer, or, of those
	that burst, is gone; one that carries a weapon drops it, or its
	ammo, to be picked up, weapons.inc.

*	What moves hunts: our own, not the game's. Seeing the player, or
	hearing a shot, it wakes; those asleep look in turn, a sixteenth of
	them a frame, so their sight is spread over the frames. A shot is heard
	as the game had it: from the player's sector on into each next to it
	across a line open between them, not through a shut door, past no
	more than one line flagged to block sound, however far, hunt.inc's
	(hunt-noise); one the level says lies in ambush wakes only by seeing
	the player. Awake, it goes the way of least cost to
	where the player is, through the subsectors of the level, a graph of
	`lib/nav`, round what is in its way, up no step higher than a player
	climbs, opening a plain door in its way, as the game let it, not one
	of a key nor one hidden as a wall; seeing the player near enough it
	stops, aims and shoots, the nearer the likelier it hits. The player
	has 100 of health, on the status line, and dead begins the level
	again.

*	The gun: the WAD's pistol, in front of the eye where the game drew it
	on its screen, going through its frames as it fires, its flash for a
	moment; a puff where a shot meets a wall, blood where it meets what
	moves. It aims as the game did, not up or down with the eye: at the
	nearest thing that moves in line with the way the eye faces round,
	seen, up or down to it as far as the game's view was high; if there
	is none, the way the eye looks. A line flagged to keep the player out
	is seen and shot through.

*	The sky: the WAD's, wrapped round the eye as the game had it, with no
	top, so what nothing nearer covers is sky, over the walls round an
	open place and past the far off; above the top of its picture, which
	the eye sees looking up, the colour its top row has most, and below
	its bottom its bottom row's.

*	Doors and lifts: set going as the lines of a level say, used, a door's
	own or a switch's, a door of a key only with a key of its colour held, or walked over, a door opening and shutting again
	after a while, a lift going down and coming back up, each with its own
	sound from where it is.

*	Teleports: a line of one walked over from its front sends the player
	to the teleport's thing in a sector of the line's tag, facing its
	way, with its sound and its fog.

*	Walking: the player bounced off the lines in its way and sliding along
	them, up a step of no more than 24 and under no ceiling lower than 56,
	on the floor under it, falling to a floor below.

## Using it

*	The toolbar: the level before and after; the next WAD, or Freedoom
	fetched if there is none; walking or flying; what draws it, the nodes
	or the GPU; the music, the user's Jukebox favourites, the song
	before, play or pause, and the song after; and the game's time,
	paused or going, and paused a step of it, a tic of the game's, 1/35
	of a second, to look at a frame at a time.

*	The mouse over the picture: its left button held fires, as often as
	the weapon may, so the chaingun's stream goes on; its right button
	dragged looks about; its wheel
	turned down goes forward and up goes back, and turned to the side
	looks left and right.

*	W A S D or the arrows move, the arrows to the side turn; flying, R
	goes up and F down.

*	Flying is not of the game: an eye free of the level, through its
	walls and over it, to look a level over, what moves not hunting and
	nothing hurting the player; walking is the game.

*	The space fires, as the left button does, and held fires as often as
	the weapon may.

*	The number keys choose a weapon, if it is had: 1 the fist, 2 the
	pistol, 3 the shotgun, 4 the chaingun, 5 the rocket launcher, 6 the
	plasma gun, 7 the BFG. The chainsaw is 1 too and the super shotgun,
	of the second game's WAD, 3, the key again the other of the two. The last three fire what flies, on till it
	meets a wall, a thing, a floor or a ceiling, and bursts: a rocket's
	burst reaches round it, the player too, the BFG's further, and a
	plasma bolt's only what it hits. The fist and the pistol are had
	from the start, the others picked up, each then held; ammo, of
	bullets, shells, rockets and cells, health and armour are picked up
	too, each no more than its most, a health bonus and the soul sphere
	to 200. Green armour, 100, takes a third of each hurt, off itself,
	blue, 200, a half, and a bonus adds 1. The backpack doubles the most
	of each ammo and gives some of each; the megasphere, health and armour
	of 200; berserk, health of 100 at least and the fist held. And for a
	while: invulnerability, 30 seconds, nothing hurting, the view in the
	WAD's own grey map for it; partial invisibility, 60, what moves a
	quarter as likely to hit; the radiation suit, 60, the floors that hurt
	not hurting; light amplification, 120, every place lit full; and the
	computer map, the level's every line on the automap, for the level.
	The floors that hurt do so as the WAD's sectors say, 5, 10 or 20 a
	little under every second. The status line says the health, the weapon and its ammo.

*	Tab shows the automap in place of the view, north up, the player in
	its middle an arrow its way, the lines of the sectors it has been in:
	walls red, steps brown, a ceiling's height yellow, and with the
	computer map the rest grey.

*	The status bar: the WAD's own, laid out as the game had it, under the
	view, whose middle is that of the part over the bar, as the game's, the held weapon's ammo, the health, the
	weapons had, the face, hurt as the health goes, the armour, the
	keys picked up, and each ammo and its most.

*	E or the right button clicked, not dragged, uses what is in front:
	a door, a switch.

*	The window's max and min buttons: 1024 by 768 and 640 by 480.

The WAD and the level, by name, walking or flying, the nodes or the GPU,
the music on or off and the size are kept in the user's `loom.tre`, each
as it is chosen, and the game as it is, gone on with when Loom is opened
again on that level: where the player is and looks, its health, armour,
weapons, ammo, keys and powers, what has fallen, been taken and been dropped,
what is awake and where, and how far each door and lift has moved.

## The levels

The levels are Freedoom's, `freedoom.github.io`, the levels, pictures and
sounds of its two games made for anyone to use, under its BSD licence: its
release, a zip of `freedoom1.wad` and `freedoom2.wad`, is fetched from its
project on GitHub the first time Loom is opened, by a child, and kept in
the tree's `downloads/freedoom/`. Each WAD found there is read, a user's own
too, put beside them.

## How it is made

`apps/games/loom/`:

*	`app.lisp`: the window, the eye, walking and flying, and the frame.

*	`wad.inc`: a WAD read, its directory and its lumps as wanted; a level's
	things, lines, sides, corners, sectors and its tree, a bsp of
	`lib/math/bsp.inc`, `docs/lisp/bsp.md`; the palette and its maps; a
	flat, a patch and a wall's texture of its patches, each as columns.

*	`bake.inc`: a level made what is drawn. A floor or a ceiling is a
	subsector's, the cell of its leaf cut by its segs, a fan of triangles,
	the cells welded first so neighbours share their corners exactly, with
	no hairline between;
	a wall is a line's, a middle, a lower, an upper and a middle seen
	through. Every picture is a box of the one atlas, a picture's columns
	its rows, so a run of a column is one copy into it; a turn of pictures
	the one box, one after another down it. The pictures that turn and the
	lights by a sector's special are as the game has them, by name and by
	number.

*	`things.inc`: what each kind of thing looks like, its sprite and frame,
	how far round it stands in the way, whether it is taken, and of one
	that moves the frames it falls by.

*	`movers.inc`: the doors and lifts, what sets each going and how it
	moves. A sector's height is its own in the level, so what is drawn and
	what is walked on are the one.

*	`walk.inc`: the player of a world of `lib/physics`, `docs/lisp/physics.md`,
	its lines in the way fixed boxes along them, and what moves when it
	hunts, a ball of the same size.

*	`weapons.inc`: the weapons and what is picked up, our own: how often
	each fires, its pellets and their spread, how far it reaches and its
	ammo, the pictures and sounds the WAD's; what each thing picked up
	gives, the powers too, the app keeping those of a while.

*	`hunt.inc`: the hunt: the level's floor a graph of `lib/nav/graph.inc`,
	a node each subsector, linked across its edges where they may be
	walked over, a link's cost asked of the sectors as they are when a
	route is found; and each that hunts a `Nav` of `lib/nav/nav.inc`
	that follows its route, `docs/lisp/nav.md`, its moves given to its
	body in the walk's world.

*	`sounds.inc`: a WAD's sounds kept as `.wav` under the tree's `cache/loom/`
	and played from where they are.

*	`fetch.inc` and `fetch_child.lisp`: Freedoom fetched by a child of a farm
	of one, `lib/net/http.inc`, its zip read, `lib/files/zip.inc`, each WAD
	written under another name and named a `.wad` only once it is whole.

*	`level_vertex.shader`, `sprite_vertex.shader` and `level_lit.shader`:
	a vertex of a level and a thing, an instance of a square, each with its
	box of the atlas; the one pixel shader of both, the atlas read in its
	box, repeated, the picture of a turn it is now, the palette's map of
	its light as it is now, and the sky wrapped round the eye.

A frame is six draws given to a `(Render-tris)`,
`lib/gpu/render_farm.inc`, `docs/ai_digest/render_farm.md`: a box round
the eye, every face of it the sky, turned with the eye but never nearer,
behind all the rest; the level's mesh, of the sectors that never move,
the mesh of those that may, made again as they move, the things, the
square drawn once for each; the gun, the square again, through a lens of
its own that keeps it in front of the eye, nearer than any wall; and the
status bar the same, nearer than the gun. The view is 90 degrees across. A level
of Freedoom bakes in a tenth to a quarter of a second, 5,000 to 29,000
triangles.
