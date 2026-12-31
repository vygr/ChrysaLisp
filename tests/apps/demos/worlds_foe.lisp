(report-header "Worlds: the black ball, where it lives, how it comes to the ball and shoves it, and what ends it")

(import "./worlds.inc")
(import "apps/demos/worlds/foe.inc")

(defun ws-foe (board world cell &optional super)
	; (ws-foe board world cell [super]) -> try
	;a try at a board with a black ball in it, no water and no sticky floor
	(defq try (Roll board (first *feels*)))
	(set try :foe (Foe try world cell 3 super))
	try)

(defun ws-run (try secs &optional lean_x lean_z)
	; (ws-run try secs [lean_x lean_z]) -> (sym ...)
	;so many seconds of it, tilted, and all that the black ball said
	(defq said (list) n (n2i (* secs (const (n2d +roll_rate)))))
	(while (>= (-- n) 0)
		(. try :step +roll_dt (ifn lean_x +double_0) (ifn lean_z +double_0))
		(setq said (cat said (. (get :foe try) :said))))
	said)

;where it lives, but for that of a stack's levels, worlds_jumps
(assert-eq "none in two worlds that are the same" :nil (foe-lair (ws-board 12 1 0 11 '() 0) 4))

;a row, and the ball in it, that nothing tilts
(defq ws_row (ws-board 12 1 0 11 '() 0) ws_open (ws-board 12 1 3 11 '() 0) ws_try (ws-foe ws_open +side_light 8) ws_was (first (. ws_try :place)) ws_said (ws-run ws_try +double_6))
(assert-true "it comes to the ball, draws back and shoves it, and it is moved"
	(and (find 'wind ws_said) (find 'shove ws_said) (< (first (. ws_try :place)) (- ws_was +double_1/4))))
(assert-true "the two are never in one place"
	(> (roll-far (. ws_try :place) (. (get :foe ws_try) :place)) (const (* (+ +ball_radius +foe_radius) (n2d 0.8)))))

;the try holds it: were it to hold the try, neither would ever be let go of
(assert-true "it does not hold the try that holds it" (notany (# (eql (second %0) ws_try)) (tolist (get :foe ws_try))))

;in the other world it keeps off, and does not touch the ball
(setq ws_try (ws-foe ws_row +side_dark 8) ws_said (ws-run ws_try +double_6))
(assert-list-eq "it lets a ball of the other world be, but comes near, in its own" (list '() :t +side_dark)
	(list ws_said (<= 1 (. (get :foe ws_try) :cell) 3) (. (get :foe ws_try) :world)))
(setq ws_try (ws-foe ws_row +side_dark 8 :t) ws_said (ws-run ws_try +double_10))
(assert-true "one of the other kind comes across" (and (find 'cross ws_said) (= (. (get :foe ws_try) :world) +side_light)))

;what is deadly: it goes round to where there is none, but not if it is tilted
(defq ws_pit (ws-board 12 1 0 11 (list (board-item +trick_gap 5 +side_both)) 0))
(assert-list-eq "a pit is no way to go, a trap of the other world is" '(:nil 8)
	(map (# (elem-get (foe-field %0 (board-on %0) +side_light 0 0) 8)) (list ws_pit (ws-board 12 1 0 11 (list (board-item +trick_trap 5 +side_dark)) 0))))
(setq ws_try (ws-foe ws_pit +side_light 8) ws_said (ws-run ws_try +double_3))
(assert-eq "it keeps off a pit" :nil (. (get :foe ws_try) :gone))
(setq ws_try (ws-foe ws_pit +side_light 6))
(elem-set (. (get :foe ws_try) :vel) 0 +double_-3)
(setq ws_said (ws-run ws_try +double_2 +double_-1))
(assert-true "sent at one, it is gone" (and (find 'gone ws_said) (= (. (get :foe ws_try) :gone) +trick_gap)))
(assert-true "and goes on going, whatever the ball does" (progn
	(defq was (get :gone_for (get :foe ws_try)))
	(. ws_try :slosh +roll_dt +double_0 +double_0)
	(> (get :gone_for (get :foe ws_try)) was)))

;cut off from the ball, it goes as near as it can roll, and waits; then it
;sinks into the floor, does not touch the ball, and comes up elsewhere
(defq ws_wide (ws-board 12 2 0 23 (list (board-item +trick_gap 9 +side_both) (board-item +trick_gap 21 +side_both)) 0))
(setq ws_try (ws-foe ws_wide +side_dark 22) ws_said (ws-run ws_try +double_4))
(assert-list-eq "cut off, it is as near as it can get, and waits there" '(10 ()) (list (. (get :foe ws_try) :cell) ws_said))
(setq ws_said (ws-run ws_try (const (n2d 1.4))))
(assert-list-eq "it sinks, in sight, where it was" '((sink) 10 :t)
	(list ws_said (. (get :foe ws_try) :cell) (< +double_0 (get :up (get :foe ws_try)) +double_1)))
(setq ws_said (ws-run ws_try +double_1))
(assert-true "and comes up nearer, some cells from the ball" (and (find 'rise ws_said)
	(elem-get (foe-field ws_wide (board-on ws_wide) +side_dark 0 0) (. (get :foe ws_try) :cell))
	(>= (roll-far (. ws_try :place) (. (get :foe ws_try) :place)) +double_3)))
(ws-run ws_try +double_1)
(assert-eq "all of it" +double_1 (get :up (get :foe ws_try)))
