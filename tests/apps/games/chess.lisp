(report-header "Chess: the child that has the moves, its answers and its end")

(import "apps/games/chess/app.inc")

;on this node, as only here is it seen to have gone
(defq cs_box (mail-mbox) cs_board "RNBQKBNRPPPPPPPP                                pppppppprnbqkbnr    "
	cs_kid (open-remote "apps/games/chess/child.lisp" (task-nodeid) +kn_call_pin))
(defun cs-ask (kind color)
	; (cs-ask kind color) -> str
	;a job as the app sends it, and what the last of its answers says: a
	;search says how it goes on the way, "s"
	(mail-send cs_kid (setf-> (cat (str-alloc +chess_job_size) cs_board)
			(+chess_job_reply cs_box) (+chess_job_move_time +second)
			(+chess_job_type kind) (+chess_job_color color)))
	(while (= (getf (defq cs_msg (mail-read cs_box)) +reply_type) (code "s")))
	(slice cs_msg +reply_data -1))

(assert-eq "20 moves to begin with" (* 20 +chess_board) (length (cs-ask +chess_kind_get_moves +white)))
(assert-eq "and as many for black" (* 20 +chess_board) (length (cs-ask +chess_kind_get_moves +black)))
(defq cs_move (cs-ask +chess_kind_move +white))
(assert-true "a move of the time given is one of them"
	(find cs_move (partition (cs-ask +chess_kind_get_moves +white) +chess_board)))
(mail-send cs_kid "")
(while (mail-validate cs_kid)
	(task-sleep 10000))
(assert-true "told to go, it goes" (not (mail-validate cs_kid)))
