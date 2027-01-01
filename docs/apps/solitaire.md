# Solitaire

`Solitaire`, in the games, is the marble game for one, played at the same table
as [Chess](chess.md), with the same sets, lamp, views and light of the day. It
needs a GPU.

A marble jumps over the one next to it into an empty hole, and the one it went
over is taken. The game is to be left with one, and best of all in the hole that
was empty at the start.

*	Click a marble and the holes it can go to are marked. Click one of those, or
	drag the marble there.

*	One that is taken rolls into the groove round the board, and lies there by
	the last. Taken back, it rolls round again and returns to its hole.

*	The line under the board says how many are left, and when there is no jump
	left to make.

## The Boards

`Board` picks one of four, and begins a new game on it:

*	1, the triangle, 15 holes. A marble jumps along any of its three ways.

*	2, the English board, 33 holes, the middle one empty.

*	3, the French board, 37 holes. From its middle it can not be solved, so it
	begins with one empty that it can be from.

*	4, the German board, 45 holes, the middle one empty: nine in a row each way,
	so its marbles are smaller.

## Auto Play

The button with two arrows by `Board` has the game solve itself from wherever
you have got to, and plays it out a jump at a time. Press it again to stop. The
jumps it found are in the game, so the player's buttons step through them, and a
jump of your own, one taken back or a new game goes on from where it is.

*	On every board but the French it ends in the hole that was empty at the start
	if that can be done.

*	If it can not be done from where you are the line under the board says so, and
	that is certain. Of the French and the German, and seldom of the English,
	part way through, it may say that no way was found: there may be one.

## Showing A Game

The buttons of the player go through the game so far a jump at a time, or play
it from the start. The board, the game and where you were in it are there when
the window is opened again.

## Its Parts

*	`boards.inc` is the boards and every jump of each, `match.inc` a game, and
	`board.inc` the round board with its marbles and its groove.

*	`solve.inc` is the solver and `lisp.vp` the part of it that is a native. It
	goes a jump at a time and not down one line of play after another: all the
	positions so many jumps on are kept, each once. When there are too many, those
	whose marbles are nearest the middle are, by the squares of how far off they
	are. If a level comes out empty and nothing was ever left out, there is no way.
	It keeps 4,096 to begin with, which does from the start of each board in about
	10 ms, and then 262,144. It runs in a task of its own, `peg-solve`, so the
	picture goes on.

*	All else is the table, [table.md](../lisp/table.md).
