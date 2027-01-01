# The Table

`lib/table/` is a game of two sides at a board, all of an app but the game
itself: the board on its table in 3D, with a lamp and a clock, six sets, the two
chairs and the view from above, the day that goes by, men that go to their
squares and stand by the board when taken, undo and redo, who plays each side
and how hard the machine thinks, a panel of games to look at, and all of it
kept as it was left. `apps/games/chess/` and `apps/games/draughts/` are played
at it, and are where to start from. A game of one on a board of its own is played
at it too, as `apps/games/solitaire/` is, one of two sides on a board of its own, as
`apps/games/backgammon/` is, and one with no board at all, as
`apps/games/twist/` is.

## What A Game Brings

An app has three things:

```vdu
(import "lib/table/play.inc")

(table-window "Draughts" :sites ((ui-buttons ("Archive") +event_archive)))

(defclass Draughts () (Table-game "Draughts" 100) ...)

(defun main ()
	(table-main (Draughts)))
```

*	**The window**, `(table-window name [:sites buttons])`, with the buttons of where
	else it has games from, if anywhere, or `:none` for one with no games of
	others to show, and that can not be drawn.

	It has the three buttons of how smooth the picture is, nothing, edges and all,
	and of how many rays, [nest.md](nest.md), in every game, kept with the rest of how it was left.

*	**The game**, a class of `(Table-game name version)`, `game.inc`. Each of
	its methods does what most games want till it is written again: `(:men)`
	the shapes of the men, `(:thinker)` who thinks, `(:open)` to make its match,
	`(:known)` a move that needs no thought, `(:choose)` which of several ways
	to one square, `(:stuffs)` what its men are of if not as a set has them.
	`(:pressed at)` is a square pressed that is no man of his, a throw of the
	dice say, `(:man_box at man)` what he is picked by where he is seen, and
	`(:undo)` and `(:redo)` how much is taken back at once if it is not a
	move and its answer. `(:lately texts at)` is the last moves as the line
	under the board has them.
	Its settings are how high and wide a man is to click, its famous games, and
	`:light_a1`, for men on the light squares.

*	**The match**, a class of `(Table-match opens)`, `match.inc`: its rules,
	asked for as what may be done, what is done, how a move is written, who is
	on a square and how it ended. What comes before and after a place in a
	game, undo and redo and how it is won are the library's.

A move is a number, the square from in its low byte and the square to in the
next, and what more a game says of it over those. A square is a byte, its rank
over its file, `squares.inc`.

## A Board Of Its Own

`(:board)` of a game gives what it is played on, `(Table)` if it is not written
again, 64 squares and a clock. Another is a class of `(Table-desk men)`,
`board.inc`, the table and its lamp with nothing on it. It puts its board in the
scenery, ends with `(. this :built)`, and has:

*	`(:place at)` where a square is, and `(:at place)` which one a place on the
	board is, `:nil` for none.

*	`(:aside black slot)` where a man who is taken goes, and `(:over from to part
	high)` how he gets there, if not straight.

*	`:round`, `:t` if it has no corners: the eye then goes straight from one view
	to another, with no look at what would come out of the frame between.

*	`(:ends round)` what is to be in the frame, by an eye so far round it, and `(:man kind black at own)` if its
	men are not made by `(:men)` of the game.

## A Game Of One

Its `:sides` is `:nil`, and its `:seats` the chair and the view from above. Its
window is given tools of its own, which stand where those of the two sides would,
and then what is picked by a number, a board say, which goes at the end by the
set: `(table-window "Solitaire" :tools ((ui-solve-bar)) :picks ((ui-label ...) ...))`.
`(:stands ended black)` is what the line under the board says of it. After those
may come the least size of its picture and how many sets it has.

### One That Solves Itself

A class of `(Table-solves name version)`, `solve.inc`, is one that can look for a
way from wherever it is and play that. Its `(ui-solve-bar)` is one of the tools
of its window. A way is looked for by a task of its own, for a minute at most,
with the game's own `solve.inc`, and is heard only if the match is still where it
was asked for. Solitaire and Twist are of it, each with:

*	`(:solver)` the form that finds the way, `(peg-solve which mind)` say, the
	moves of it in order, or `:nil` if there is nothing to solve. All there is to
	know of the place is in it.

*	`(:answer value)` what is said of it and the moves, `(said moves)`, if the
	solver gives more than those.

*	`(:looked)` in its `(:stands)`: that it looks for a way, or that there was
	none.

## One With No Men

What is played need not be men on squares. Twist's layers turn, and it has these
of `(Table-game)` for its own, each of them the table's till it is written again:

*	`(:go)` the match is at another place, and what is seen is to go there;
	`(:put)` what is on its way, where it is now; and `(:lay)` all of it given to
	the board. Each gives `:t` if it did it.

*	`(:pointer msg buttons at)` the mouse on the picture, `:t` if it was the
	game's.

*	`(:materials num lamp_on)` what a set is of, and `(:lamp)` the light there is
	by night, where it is, which way it shines and how big it is. `(Table-desk
	men :t)` is a table with no lamp on it.

*	`(:sun_way way)` where the sun is, by where the day has it.

*	`(:keep)` and `(:keep_back kept)` what it has of its own to be found again,
	and `(:close)` what it lets go of.

*	`(:auto_time)` how long there is from one move to the next of a game that
	plays itself.

*	`:sizes` of its picture, `:sets` how many, `:room_more` more light from the
	room, and `:over_flat`, 0 for a view from above that is as an eye sees it.

What moves may have its shade cast by something simpler, put in the board's
`:shades` as its men are in its `:men`: only that casts one then, and it is not
seen. The soft edge of a shade is of plain boxes and what is met by its spans,
[nest.md](nest.md); a block with round edges has a hard one. Twist has a box for
all of the cube, and one for each part of it while a layer turns.

## Who Thinks

`(Table-think child table power mate task reply)`, `think.inc`, is a farm of
children on this machine with one table of what is known that all of them
share. Half look as deep as is wanted next and the rest one deeper, so there is
a best move at any time after the first. A child is a file of the game's own,
whose job is `(table-thinks msg mbox made think)`. Chess thinks by natives,
Draughts in Lisp.

One that shares no table, Backgammon's, is of `(Table-farm child most patience task
reply)`, which the other is of too: the children, made as they are wanted,
`(:farm_open)`, and let go of, `(:farm_close)`.

## Its Parts

*	`names.inc` the sizes, and each part that can be of its own material;
	`sets.inc` the six sets; `men.inc` both sides of a design, a round man and what
	he is of, and how one goes from place to place; `board.inc` the table with all on it, `(Table)`.

*	`framing.inc` and `eye.inc` where it is seen from, and what is under the
	pointer; `light.inc` the sun, the moon, the lamp and the clock's time.

*	`play_match.inc` the men as they go and the match as it is played,
	`games.inc` games as text, `panel.inc` the list of them, `play.inc` the
	window and the loop.

*	`vars.inc` the vars all of it goes by. They are the app's own, as those of
	`lib/gpu/app_view.inc` are.
