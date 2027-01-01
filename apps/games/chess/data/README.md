# Chess's data

What Chess plays from and shows, that is not of its own making.

## The openings

`openings_a.tsv` to `openings_e.tsv` are the names of some 3,800 openings,
with the moves of each, a file to each letter of the codes of the
Encyclopaedia of Chess Openings. They are the files `a.tsv` to `e.tsv` of
`github.com/lichess-org/chess-openings`, as they were on 1 January 2027, and
in the public domain, CC0. Each line is a code, a name and the moves, with a
tab between.

The book the machine plays from is worked out from them, `../book.inc`, the
first time Chess is run, and kept in `cache/chess/`.

## The famous games

`famous.pgn` is 23 games, 1834 to 2021, that have names of their own or are
of a match that is remembered: the moves alone, with who played, where and
when. Most are as Wikipedia's article of the game has them, two as Lichess
has them, and the rest from the article of who played it or the event. Every
one is played through by the rules to its end by
`tests/apps/games/chess.lisp`. A part of a date that is not known is `??`.
