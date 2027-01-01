# Twist

`Twist`, in the games, is the puzzle cube, drawn at the same table as
[Chess](chess.md) with the same lights of the day, in a square window. By night a
strip light hangs over it in place of the lamp. It needs a GPU.

## Playing

*	Drag a tile with the left button, and the layer it is in goes with your hand.
	Each quarter holds it as a magnet does: let go of it a little way round and it
	springs back, past that and it goes on and clicks home.

*	Drag with the right button, or anywhere off the puzzle, to turn all of it in
	your hand. The wheel goes nearer and further off.

*	The keys `u` `d` `l` `r` `f` `b` turn the faces up, down, left, right, front
	and back, and with a shift the other way.

*	The first of the tools scrambles it, by turns as a hand would, so it can
	always be solved. Next to it turns are taken back and made again.

The line under the picture says how many turns you have made, the last of them,
and when it is solved.

## The Puzzles

`Kind` picks one of four, solved to begin with: 2x2x2, 3x3x3, 4x4x4 and 5x5x5.
`Set` picks what it is made of: plastic, white plastic, marble, metals or jewels.

## Solving It

The button with two arrows by `Kind` has the puzzle solve itself from however it
is now, a turn every two seconds. It goes by that alone, and not by how it was
scrambled. Turn a layer and it stops, and is yours from there, or press the button
again. `Esc` holds it.

*	A 2x2x2 is solved in the fewest turns there are.

*	A 3x3x3 takes some 20 turns, and about a second and a half to find them.

*	There is no solver yet of a 4x4x4 or a 5x5x5.

The turns it found are in the game, so the player's buttons step through them.

## Showing It Again

The puzzle, the turns made of it, how it is turned in the hand and where it is
seen from are there when the window is opened again. It plays its way to where
you left it.

## Its Parts

*	`kinds.inc` is the pieces and the turns of each puzzle. A piece is where it is
	when solved, and which of the 24 ways a cube can be put down it has been
	turned by since.

*	`match.inc` is a game of it, `board.inc` how it is drawn, `sets.inc` what it
	can be made of, and `app_impl.lisp` the hand, the magnets and the sounds.

*	`solve.inc` is the solver and `lisp.vp` the part of it that is a native. A
	few facts of a puzzle, which corner is where, which way each edge faces, are
	kept as marks on its pieces, and a table is made of what each turn makes of
	each. The search goes by those and by how far off solved each two of them are
	together. A 3x3x3 is done in two parts, H. Kociemba's way. The tables take
	0.4 seconds on an M4, each time it is asked, in a task of its own.

*	All else is the table, [table.md](../lisp/table.md).
