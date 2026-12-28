;lf macro
(defmacro LF () "\n")

;a board is a string: its squares a row at a time, black's first, black's
;pieces capitals, a space an empty one. Then which may still castle, the
;short way and the long, a space if so, an x if not
(defq +chess_squares 64)
(enums +chess_board 0
	(erange square +chess_squares)
	(enum black_short black_long white_short white_long))

;the board a game starts with
(defq +chess_start "RNBQKBNRPPPPPPPP                                pppppppprnbqkbnr    ")

;board square/piece types
(defq +white 1 +empty 0 +black -1)

(enums +chess_kind 0
	(enum move get_moves))

;job structure, named for the app, lib/task/jobs.inc has a +job
(structure +chess_job 0
	(netid reply)
	(long move_time)
	(byte type color)
	(offset board))

;what a reply is: the board moved to, all the boards that may be, a run of
;them, the game ended and how, or a word on how the search goes
(enums +chess_reply 0
	(enum board moves ended said))

;child reply, its type a +chess_reply
(structure +reply 0
	(long seq)
	(byte type)
	(offset data))
