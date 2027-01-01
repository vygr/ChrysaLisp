# Draughts

`Draughts`, in the games, is played at the same table as
[Chess](chess.md), with the same sets, lamp, clock and views, and all that is
said there of playing, showing a game and the files of games is so here too.
It needs a GPU.

The rules are the English ones: a board of 8 by 8, twelve men each, and black
begins.

*	A man goes one square forward, slantwise. He takes by going over a man of
	the other side to the empty square behind him, and goes on as long as he
	can.

*	Who can take must, and the line under the board says so. If there is more
	than one to take, which is yours to pick.

*	A man who comes to the far edge is a king, two men high, and his move is
	over. A king goes and takes both ways.

*	Who has no move has lost. It is drawn when a position comes the third
	time, or after forty moves each with nothing taken and only kings moved.

The men stand on the light squares, as clear stones are not told apart on dark
ones. In the first set both sides are crystal, with a pearl let in on white's
and an onyx on black's.

## Showing A Game

The folder button puts up 23 famous games, 1841 to 2002, among them those of
the match of 1992 between Marion Tinsley and the program Chinook.

`Archive` looks in the Open Checkers Archive, over 22,000 games of the years
1841 to 2004. Type a player's name first, `Tinsley` say, and it lists theirs, up
to a thousand, or with no name the first thousand of all. The first time, it is
fetched from `www.fierz.ch`, some 2.4 MB, and kept in `downloads/draughts/`.
Nothing is sent but the asking for it.

`File...` opens any PDN file of the English game. In such a file a result is
black's first, who begins. Here it is white's, as in Chess.

## Its Parts

*	`rules.inc` is the rules and how a move is written, `mind.inc` how good a
	position is and the search, `think.inc` and `thinker.lisp` the thinkers,
	one to a core, and `match.inc` a game with its moves.

*	`pieces.inc` is the men, `games.inc` the archive, and `data/README.md`
	where the data is from.

*	All else is the table, [table.md](../lisp/table.md).
