# Twist

`Twist`, in the games, is the puzzle cube and its cousins, drawn at the same
table as [Chess](chess.md) with the same lights of the day, in a square window.
By night a strip light hangs over it in place of the lamp. It needs a GPU.

## Playing

*	Drag a tile with the left button, and the layer it is in goes with your
	hand. Each quarter, or third, holds it as a magnet does: let go of it a
	little way round and it springs back, past that and it goes on and clicks
	home.

*	Drag with the right button, or anywhere off the puzzle, to turn all of it in
	your hand. The wheel goes nearer and further off.

*	The keys `u` `d` `l` `r` `f` `b` turn the faces up, down, left, right, front
	and back, and with a shift the other way. Of a Pyraminx and a Skewb they
	turn the corners called so, below.

*	The first of the tools scrambles it, by turns as a hand would, so it can
	always be solved. Next to it turns are taken back and made again.

The line under the picture says how many turns you have made, the last of them,
and when it is solved, and as it moves how many frames a second there are.

The three buttons before `Set` are how smooth it is as it moves: nothing, its
edges, which is the quickest that looks well, or all of it. The one after them is
how many rays: `A` finds as many as keep up with the display, and `2`, `3` or `4` is
so many whatever that takes. Held still it is always the best there is, and the line
under the picture says `max quality` once it is there.

## The Puzzles

`Kind` picks one of six, solved to begin with: 2x2x2, 3x3x3, 4x4x4, 5x5x5,
Pyraminx and Skewb. `Set` picks what it is made of: plastic, white plastic,
marble, metals or jewels.

*	A **Pyraminx** has four sides and turns by thirds about its corners: `U` up,
	`L` left, `R` right and `B` back, each with the layer under it. The corner
	alone is a small letter, `u`, and what is left under both is `3U`.

*	A **Skewb** is a cube cut in half from corner to corner, four ways, and
	turns by thirds too. Those of its top are `F` `R` `B` `L`, from the front
	left one round, and those under them `f` `r` `b` `l`.

## Solving It

The button with two arrows by `Kind` has the puzzle solve itself from however it
is now, a turn every two seconds, or quicker if there are many, so that none
takes much over 50. It goes by that alone, and not by how it was scrambled. Turn
a layer and it stops, and is yours from there, or press the button again. `Esc`
holds it.

*	A 2x2x2 and a Skewb are solved in the fewest turns there are, and so is a
	Pyraminx but for its four corners, which are turned last.

*	A 3x3x3 takes some 20 turns, and about a second and a half to find them.

*	A 4x4x4 takes some 60 turns, and two seconds to find them, and a 5x5x5 some
	115, and six to ten. Each is done as people do them: the middles of its
	sides, then the parts of each edge put together, and then it is a 3x3x3.

The turns it found are in the game, so the player's buttons step through them.

## Showing It Again

The puzzle, the turns made of it, how it is turned in the hand and where it is
seen from are there when the window is opened again. It plays its way to where
you left it.

## Its Parts

*	`kinds.inc` is the pieces, the layers, the sides and the turns of each
	puzzle. A piece is where it is when solved, and which of the 24 ways a cube
	can be put down it has been turned by since.

*	`match.inc` is a game of it, `board.inc` how it is drawn, `sets.inc` what it
	can be made of, `cut.inc` the pieces of those that are not cut along the
	sides of a cube, and `app_impl.lisp` the hand, the magnets and the sounds.

*	`solve.inc` is the solver and `lisp.vp` the part of it that is a native. A
	few facts of a puzzle, which corner is where, which way each edge faces, are
	kept as marks on its pieces, and a table is made of what each turn makes of
	each. The search goes by those and by how far off solved each two of them
	are together. A 3x3x3 is done in two parts, H. Kociemba's way. The tables
	take 0.4 seconds on an M4, each time it is asked, in a task of its own.

*	`big.inc` makes a 4x4x4 or a 5x5x5 into a 3x3x3. There are too many ways to
	go for a table of how far off it is, so the best few thousand positions are
	kept after each turn, by how far off each side, or each two parts of an
	edge, is. If the sides are not found so it makes a turn and looks again. The
	edges are put together by an inner layer turned, some of the faces, and that
	layer back, which leaves the sides as they were. Two edges may be left one
	for the other on a 4x4x4, which no 3x3x3 can have, and seven turns mend
	that. `facts.inc` is what both solvers stand on.

*	All else is the table, [table.md](../lisp/table.md).
