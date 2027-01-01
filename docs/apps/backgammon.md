# Backgammon

`Backgammon`, in the games, is played at the same table as [Chess](chess.md),
with the same sets, lamp and views. Its board is a case of its own, with a tray
down each side. It needs a GPU.

White goes from the far right round to the near right, black the other way. Who
has the higher of the first two dice begins, with those.

## Playing

*	**Throw** by a press anywhere on the board, or the space bar. The dice fly
	out of their tray, bounce and roll to where they lie.

*	**Move** by dragging a man, or by pressing him and then where he is to go.
	He goes by one die at a time. Where he may go is marked, green, or red
	where he would hit a man who is alone. A die that is used goes back to its
	tray, so those on the board are what is left to play.

*	A man who is hit stands on the bar, and has to come in before any other may
	go. With all of yours in your home they go off into the tray, by dragging
	them there.

*	The line under the board says what is to be played. If nothing can be, it
	says so, and a press goes on.

*	**Take back** goes to before the last man you moved, with all that the
	machine did since. The dice of a game are there from its start, so a throw
	that is taken back is the same when it is thrown again.

You must use both dice if you can, and if only one of them, the higher. The
game lets you do nothing that would leave you short of that.

A game won before the other has a man off is a gammon, worth two, and with one
of his still on the bar or in your home a backgammon, worth three. There is no
doubling cube.

All else, who plays each side, the day, the sets, and going back and on through
a game, is as in Chess. A game is kept as it was left.

## The Machine

It plays by a small neural network that nobody told how to play. It learnt by
playing itself, as Tesauro's TD-Gammon did in 1992: after each game what it
thought of every position in it is moved nearer to what it thought of the next,
and of the last to how the game ended. After some minutes of that it had found
for itself the points the books say to make with a first 3 1, 4 2, 6 1 and 5 3.

How hard it plays is how far it looks. The first button plays what the network
likes best at once. The second looks at the best eight by each of the 21 throws
the other may have, and the third at the best four of those by every throw after
that too, by as many cores as there are.

## Its Parts

*	`rules.inc` is the rules and the dice, and `match.inc` a game with its
	moves, where a throw is a move as any other.

*	`mind.inc` is what may be done with a throw and what the network is shown,
	`think.inc` and `thinker.lisp` the thinkers, and `data/mind.tre` the
	network.

*	`train.lisp`, `train_child.lisp` and `train.inc` teach it, with how to run
	that at the head of the first.

*	`board.inc` is the board and its men, `dice.inc` the dice as they go.

*	All else is the table, [table.md](../lisp/table.md).
