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

;where it lives: none for a beginner, nor where the two worlds are the same;
;the same each time, on a cell with nothing on it, some way from the start
(defq ws_all (map first (ws-stack 3)) ws_homes (map (# (foe-lair %0 3)) ws_all))
(assert-true "none in an easy level" (notany (# (foe-lair %0 2)) ws_all))
(assert-eq "none in two worlds that are the same" :nil (foe-lair (ws-board 12 1 0 11 '() 0) 4))
(assert-true "in most of a harder stack" (>= (length (filter identity ws_homes)) (/ +board_levels 2)))
(assert-list-eq "the same each time" ws_homes (map (# (foe-lair %0 3)) ws_all))
(assert-true "some may come across and some not" (< 0 (length (filter (# (foe-super? %0 4)) ws_all)) (length ws_all)))
(assert-true "none that may in an easier level" (notany (# (foe-super? %0 2)) ws_all))
(assert-true "its home has nothing on it" (every (# (or (not %1) (not (board-used? %0 (second %1))))) ws_all ws_homes))

;a row, and the ball in it, that nothing tilts
(defq ws_row (ws-board 12 1 0 11 '() 0) ws_open (ws-board 12 1 3 11 '() 0) ws_try (ws-foe ws_open +side_light 8) ws_was (first (. ws_try :place)) ws_said (ws-run ws_try +double_6))
(assert-true "it comes to the ball, draws back and shoves it" (and (find 'wind ws_said) (find 'shove ws_said)))
(assert-true "and the ball is moved by it" (< (first (. ws_try :place)) (- ws_was +double_1/4)))
(assert-true "the two are never in one place"
	(> (roll-far (. ws_try :place) (. (get :foe ws_try) :place)) (const (* (+ +ball_radius +foe_radius) (n2d 0.8)))))

;the try holds it: were it to hold the try, neither would ever be let go of
(assert-true "it does not hold the try that holds it" (notany (# (eql (second %0) ws_try)) (tolist (get :foe ws_try))))

;in the other world it keeps off, and does not touch the ball
(setq ws_try (ws-foe ws_row +side_dark 8) ws_said (ws-run ws_try +double_6))
(assert-list-eq "it lets a ball of the other world be" '() ws_said)
(assert-true "but comes near" (<= 1 (. (get :foe ws_try) :cell) 3))
(assert-eq "it stays in its world" +side_dark (. (get :foe ws_try) :world))
(setq ws_try (ws-foe ws_row +side_dark 8 :t) ws_said (ws-run ws_try +double_10))
(assert-true "one of the other kind comes across" (and (find 'cross ws_said) (= (. (get :foe ws_try) :world) +side_light)))

;what is deadly: it goes round to where there is none, but not if it is tilted
(defq ws_pit (ws-board 12 1 0 11 (list (board-item +trick_gap 5 +side_both)) 0))
(assert-eq "a pit is no way to go" :nil (elem-get (foe-field ws_pit (board-on ws_pit) +side_light 0 0) 8))
(assert-eq "a trap of the other world is" 8 (elem-get (foe-field (defq ws_trap (ws-board 12 1 0 11 (list (board-item +trick_trap 5 +side_dark)) 0)) (board-on ws_trap) +side_light 0 0) 8))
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
(assert-true "and the ball plays on" (list? (. ws_try :step +roll_dt +double_0 +double_0)))

;cut off from the ball, it goes as near as it can roll, and waits; then it
;sinks into the floor, does not touch the ball, and comes up elsewhere
(defq ws_wide (ws-board 12 2 0 23 (list (board-item +trick_gap 9 +side_both) (board-item +trick_gap 21 +side_both)) 0))
(setq ws_try (ws-foe ws_wide +side_dark 22) ws_said (ws-run ws_try +double_4))
(assert-eq "cut off, it is as near as it can get" 10 (. (get :foe ws_try) :cell))
(assert-list-eq "and waits there" '() ws_said)
(setq ws_said (ws-run ws_try (const (n2d 1.4))))
(assert-list-eq "it sinks, in sight" '(sink) ws_said)
(assert-true "where it was" (and (= (. (get :foe ws_try) :cell) 10) (< +double_0 (get :up (get :foe ws_try)) +double_1)))
(setq ws_said (ws-run ws_try +double_1))
(assert-true "and comes up nearer" (and (find 'rise ws_said) (elem-get (foe-field ws_wide (board-on ws_wide) +side_dark 0 0) (. (get :foe ws_try) :cell))))
(assert-true "some cells from the ball" (>= (roll-far (. ws_try :place) (. (get :foe ws_try) :place)) +double_3))
(ws-run ws_try +double_1)
(assert-eq "all of it" +double_1 (get :up (get :foe ws_try)))
