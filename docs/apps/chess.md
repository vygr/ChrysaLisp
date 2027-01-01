# Chess

`Chess`, in the games, is a board, its men and its table, drawn by the GPU. It
is played by a person against the machine, by two people at the one board, or
by the machine against itself. Any game there is a PGN of can be shown on it,
and it can be given a player's own games from Lichess and Chess.com. It needs
a GPU.

## Playing

*	Click a man and the squares it can go to are shown, then click one of
	them, or drag the man there. The move is made as you let go of the
	button: slide off the board first and there is none.

*	The buttons after the first are a new game, undo, redo, agree a draw and
	give up. Undo takes back your move and what the machine said to it.

*	A man who is taken goes to stand on the table behind his own side's edge
	of the board, in the rank and file he began in, pawns next to the board.
	He comes back from there if the move is taken back, and as a new game is
	begun all of them go to their squares.

*	White and Black are each a person's or the machine's, by their two
	buttons. Three levels say how long the machine thinks.

*	Drag the board to tilt and turn it, and the wheel brings it nearer. The
	angle you leave it at is kept. The three buttons before `Set` sit you
	at White, at Black, or straight over the board. From straight over, the
	board is flat as on a page till you drag it, and its button puts it back.

*	The three after those say what is smoothed, nothing, the edges or all of it, and
	`A` how many rays a pixel has as the picture moves: as many as keep up, or 2, 3
	or 4. Held still it always comes to all there is. `Set` is what the men, the
	board and the table are of, and the bar under the buttons the time of day.

*	The chess clock stands across the board from the lamp, a dial to each
	side on the half nearer its chair. It shows the time each side has
	used, and there is no limit to it. The button of the side to move is
	up, and that side's hands go; the red one, of the seconds, goes only as a
	move is made. It starts at a game's first move, stops
	at its end and while the game is held, and the line under the board has
	the same times to the second. A game that was fetched tells what each
	side had used at every move, and the clock shows that as you go through
	it. The famous games tell no times, so for them it goes as the game
	plays itself, by how long each move is on the board here, not by what
	the players took.

*	`Set` is which men and board are on the table. The slider is the time of
	day, which goes by the clock: a day and a night take some 66 minutes. It
	waits while the game is held.

*	Esc holds the machine, or a game that is playing itself, and lets it go
	on again.

The game, the set, the view and the rest are kept as they were left.

## The Book

While it can, the machine plays from a book, made of the names and moves of
some 3,800 openings. A move more of them go through is played more often, and
one that few do is left alone, so no two games need open alike. Out of the
book it thinks. The line at the foot of the window says what the opening is
called, by where the men stand, whichever way they came there.

## Showing A Game

The folder button puts up the list of games, 23 famous ones to begin with,
from 1834 to 2021. Click one and it plays itself from the start.

*	Play, in the middle of the arrows, stops it where it is or has it go on.
	At the end of a game it shows it again. It does so for the game you have
	just played too.

*	The arrows step it by hand, as the left and right keys do.

*	Move a man yourself, and it is your game from there, against the machine
	if that has the other side.

## Getting Games

Type a player's name in the list and click `Lichess` or `Chess.com`: their
last 100 games from the one, or from the other their last months, till there
are 100 or six months are looked through. They are
kept in `downloads/chess/`, as PGN files, and are shown from there if the site
can not be asked. No account is needed, and nothing is sent but the name.

`File...` opens any PGN file, of one game or of many. Games of other kinds,
Chess960 or Atomic say, are left out of the list.

## Its Parts

*	`mind.inc` and `lisp.vp` are the rules and the thinking, `think.inc` the
	thinkers, one to a core, `match.inc` a game with its moves, and
	`game.inc` how a game is written.

*	`book.inc` is the book and the names, `games.inc` the lists of games and
	the two sites, `data/README.md` where the data is from.

*	`pieces.inc` is the men. All else, the table, its sets, the clock, the
	views and the lists of games, is the library's that
	[Draughts](draughts.md) is played at too, [table.md](../lisp/table.md).
