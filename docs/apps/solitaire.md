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

`Board` picks one of three, and begins a new game on it:

*	1, the triangle, 15 holes. A marble jumps along any of its three ways.

*	2, the English board, 33 holes, the middle one empty.

*	3, the French board, 37 holes. From its middle it can not be solved, so it
	begins with one empty that it can be from.

## Showing A Game

The buttons of the player go through the game so far a jump at a time, or play
it from the start. The board, the game and where you were in it are there when
the window is opened again.

## Its Parts

*	`boards.inc` is the boards and every jump of each, `match.inc` a game, and
	`board.inc` the round board with its marbles and its groove.

*	All else is the table, [table.md](../lisp/table.md).
