# Loom

`Loom`, in the games, plays the levels of a game of the WAD kind in an
engine of our own. It is not a port of any game: it reads a WAD, the one file
such a game's levels, pictures and sounds are kept in, bakes each level into
what the GPU draws, and draws it through shaders of ChrysaLisp's own
language, or on the nodes of the machine where there is no GPU, the same
picture. It is a framework for games of that kind, as Drive is for driving
games: what is built on it is the author's.

It opens at once with its name up over stars, by Chris, Claude and the
Freedoom team, whose levels, pictures and sounds it plays, till its level is
there; and the first time, while those are fetched, says so.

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
	one of the way it is seen from, a spectre's a shadow, dark and half
	its pixels gone, others each tic, so it shimmers, those that move standing breathing,
	torches and keys and the rest going round their pictures. What stands
	in the way is not walked through, and what may be picked up is, walked
	over, with its sound and a message, top left, in the WAD's font. What
	moves has the health the game gave it, hunt.inc's table, each shot
	taking what the weapon does, and at none it falls with its cry, frame
	by frame, and lies where it fell, in the way no longer, or, of those
	that burst, is gone; one that carries a weapon drops it, or its
	ammo, to be picked up, weapons.inc. A barrel shot bursts, hurting
	what is near it the nearer the more, other barrels too. Hurt by
	another that moves, not of its own kind, one turns on it, as the
	game's did, and its shots and missiles hurt it; their missiles meet
	what moves. When the last of a kind falls, what the game did on its
	levels: E1M8's barons, the walls of tag 666 down; the cyberdemon of
	E2M8 and the spider of E3M8, the level over; E4M6's cyberdemon, 666
	open; E4M8's spider, 666 down; MAP07's mancubi, 666 down, and its
	arachnotrons, 667 up; the boss brain of MAP30, the end.

*	What moves hunts: our own, not the game's. Seeing the player, or
	hearing a shot, it wakes; those asleep look in turn, a sixteenth of
	them a frame, so their sight is spread over the frames. A shot is heard
	as the game had it: from the player's sector on into each next to it
	across a line open between them, not through a shut door, past no
	more than one line flagged to block sound, however far, hunt.inc's
	(hunt-noise); one the level says lies in ambush wakes only by seeing
	the player. A teleport it may take, the player's and those of what
	moves only, a link of its graph, so one waiting in a closet comes out
	as the level meant, taken when it comes to the line. Where the graph
	has no way to the player, a step too high, a lift up, a door of a key,
	it goes straight at it, as the game's always went. Each attacks as the
	game's did, hunt.inc's table: the zombieman, the shotgunner, the
	chaingunner, the spider mastermind and the SS shoot, hitting at once, the
	shotgunners three pellets; the demon, the spectre and the lost soul only
	bite, coming close to; the imp, the cacodemon, the baron and knight, the
	arachnotron, the revenant, the mancubus and the cyberdemon fire what
	flies, the WAD's fireballs, plasma and rockets, that the player may
	step from, past the others that move, and claw or bite close; the
	arch-vile burns at once and raises the dead near it, but those the
	game's would not; the lost soul flies at what it hunts, hurting it if
	it meets it; the pain elemental spits a lost soul, no more than 20 of
	them in a level, and three as it dies; the revenant's missile turns
	to the player as it flies. MAP30's eye sends a cube to each of its
	places in turn, and in its fire there what moves of a kind by the
	game's chances. Stuck, not moved in half a second and far from what
	it hunts, it goes a way clear of walls for a moment, at random, as
	the game's turned. Awake, it goes the way of least cost to
	where the player is, through the subsectors of the level, a graph of
	`lib/nav`, round what is in its way, up no step higher than a player
	climbs, opening a plain door in its way, as the game let it, not one
	of a key nor one hidden as a wall; seeing the player near enough it
	stops, aims and shoots, the nearer the likelier it hits. The player
	has 100 of health, on the status line, and dead begins the level
	again.

*	The gun: the WAD's pistol, in front of the eye where the game drew it
	on its screen, bobbing as the player walks, lowered and the new one
	raised as a weapon is changed, going through its frames as it fires,
	each weapon's own and each frame for its own time from the shot, and
	its flash with its first, `+weapons_firing` of `weapons.inc`: the
	shotgun fires upright with its flash, then pumps down and back over
	nearly a second; the super shotgun breaks open, loads and shuts. Only
	the gun that fired goes through them, not one changed to since; a puff
	where a shot meets a wall, blood where it meets what moves. It aims as
	the game did, not up or down with the eye: at the nearest thing that
	moves in line with the way the eye faces round, seen, up or down to it
	as far as the game's view was high; if there is none, the way the eye
	looks. A line flagged to keep the player out is seen and shot through.

*	The sky: the WAD's, wrapped round the eye as the game had it, with no
	top, so what nothing nearer covers is sky, over the walls round an
	open place and past the far off; above the top of its picture, which
	the eye sees looking up, the colour its top row has most, and below
	its bottom its bottom row's.

*	Doors and lifts: set going as the lines of a level say, used, a door's
	own or a switch's, the switch's picture its other, back after a second
	if it may be used again, a door of a key only with a key of its colour held, or walked over, a door opening and shutting again
	after a while, a lift going down and coming back up, each with its own
	sound from where it is.

*	Teleports: a line of one walked over from its front sends the player
	to the teleport's thing in a sector of the line's tag, facing its
	way, with its sound and its fog.

*	Walking: the player bounced off the lines in its way and sliding along
	them, up a step of no more than 24 and under no ceiling lower than 56,
	on the floor under it, falling to a floor below.

*	The end of a level: its tally, on the WAD's own picture, the level's
	name, finished, the part of those that moved killed, of the things
	counted taken and of its secret sectors found, and its time, till a
	key or a click; then the next.

*	The skill, on the toolbar, Easy, Normal or Hard: the things of the
	level of it, and on Easy the player hurt half as much and given twice
	the ammo, as the game's easiest. A new one begins the level again.

*	One Loom on the system: launched again, none.

## Using it

*	The toolbar: the level before and after; the next WAD, or Freedoom
	fetched if there is none; walking or flying; what draws it, the nodes
	or the GPU; the music, the user's Jukebox favourites, the song
	before, play or pause, and the song after; and the game's time,
	paused or going, Esc too, and paused a step of it, a tic of the game's, 1/35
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

*	`app.lisp`: one Loom on the system, else none; `app_impl.lisp`: the window, the eye, walking and flying, and the frame.

*	`level.inc`: the records of a level, a line, a side, a sector, a seg, a
	leaf and a thing, a picture and a WAD, by the names of their fields, the
	flags of a line and a thing, and a thing and a frame as they are baked.

*	`wad.inc`: a WAD read, its directory and its lumps as wanted; a level's
	things, lines, sides, corners, sectors and its tree, a bsp of
	`lib/math/bsp.inc`, `docs/lisp/bsp.md`; the palette and its maps; a
	flat, a patch and a wall's texture of its patches, each as columns.

*	`bake.inc`: a level made what is drawn. A floor or a ceiling is a
	sector's: the rings of the corners round it, from its lines, cut into
	triangles of those corners, `lib/math/triangulate.inc`, so two sectors
	meet along their line whole with no crack between. The game drew floors
	a column of the screen at a time and never needed their outlines; a
	subsector's cell, cut by its segs, shaved slivers where the node
	builder rounded a split to a whole unit, the sky through them. A sector
	of no subsector is drawn as none was; one whose lines do not go round
	all of its floor, a line of it both sides, is drawn of its subsectors'
	cells, welded so neighbours share their corners exactly;
	a wall is a line's, a middle, a lower, an upper and a middle seen
	through. Every picture is a box of the one atlas, a picture's columns
	its rows, so a run of a column is one copy into it; a turn of pictures
	the one box, one after another down it. The pictures that turn and the
	lights by a sector's special are as the game has them, by name and by
	number.

*	`things.inc`: what each kind of thing looks like, its sprite and frame,
	how far round it stands in the way, whether it is taken, and of one
	that moves the frames it falls by.

*	`movers.inc`: what a line sets going, by the specials the game had:
	used, walked over or shot, once or every time. Doors open and shut,
	some for a key, a switch of a key's door too, and one shut to open
	again after 30 seconds; lifts go down and back; floors go to the
	lowest, the highest or the next higher floor round them, 8 over the
	highest, the lowest ceiling round them, or up by 24, 32 or 512, some
	taking another floor's texture and kind as they go, so nukage made
	plain; ceilings rise or come down; crushers go and come back till
	stopped, hurting the player under them; platforms too; stairs rise a
	sector after another of the same floor; lights change; and a line
	ends the level, to the next, or to the secret one, as the game went
	on, the weapons, ammo, health and armour taken on, the keys and powers
	not. A floor and a ceiling of a sector move at once. A sector's height
	and light are its own in the level, so what is drawn and what is
	walked on are the one.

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

*	`kinds.inc`: the names of what a vertex is of, a surface or the sky, and of
	how a sector's light goes, imported by the Lisp that gives them and by the
	shaders.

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
