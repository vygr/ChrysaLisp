(report-header "Worlds: no try that can be won is said to be lost, asked all along the ways of a stack")

(import "./worlds.inc")

;a winning try is never said to be lost: asked at every state of play it
;goes through, as the app asks at any, a weak wall just broken and not gone
;through yet among them, but not again as it rolls on over a bare floor with
;nothing changed, each time as long to answer as the last
(defun ws-lost (board route)
	(defq try (Roll board (first *feels*)) bot (Bot board try route +double_1) out :nil was "" lost (list) on (board-on board))
	(until out
		(bind '(x z) (. bot :lean))
		(setq out (. bot :on (. try :step +roll_dt x z) +roll_dt))
		(when (and (not out) (not (. try :aloft?)) (<= (max (. try :running +trick_speed) (. try :running +trick_heavy)) +double_0)
				(nql was (defq play (. try :play) state (if (elem-get on (. try :cell)) (str play) (str (rest (reduce (const push) play (list))))))))
			(setq was state)
			(if (board-lost? board play (. try :had?)) (push lost (str play)))))
	(if (eql out :t) lost out))
(defq ws_cracked (ws-board 5 1 0 4 (list (board-item +trick_heavy 1 +side_light :nil 1)) 0 (list 2 +go_east (bit-mask +side_both +side_weak)) (list 1 +go_west +side_dark)))
(assert-list-eq "a wall broken and not yet gone through is no try lost" '() (ws-lost ws_cracked (first (board-solve ws_cracked (board-start ws_cracked)))))
;the first of a stack, one in the middle and the last
(assert-list-eq "nor is any state of a level's way through" '() (reduce (lambda (out level)
		(bind '(board (route &ignore) &ignore) (board-level "first light" 2 level))
		(cat out (ws-lost board route)))
	(list 0 (/ +board_levels 2) (dec +board_levels)) (list)))
