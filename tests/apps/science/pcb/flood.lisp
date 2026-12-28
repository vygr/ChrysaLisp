(report-header "Pcb: the native flood marks each node of a board with how many steps it is from the start")
;flood.inc is the VP the natives of the router are made of, asked here
;through the board
(defq *app_root* "apps/science/pcb/")
(import "apps/science/pcb/router.inc")

(defq +pw_w 11 +pw_h 6 +pw_wall 5 +pw_radius 0.1 +pw_gap 0.1 +pw_via 0.3)
(defun pw-board (vias_cost)
	;moves of one along and one up, on both layers
	(Pcb +pw_w +pw_h 2 1 0 vias_cost 1 1 1))
(defun pw-flood (pcb end)
	; (pw-flood pcb end) -> marks
	;the board as the flood from its first corner leaves it
	(defq starts (Fset 11))
	(. starts :insert (nums 0 0 0))
	(. pcb :mark_distances starts (list end) +pw_radius +pw_gap +pw_via)
	(map (const identity) (get :nodes pcb)))
(defun pw-says (fn)
	; (pw-says fn) -> marks
	;what it should be, (fn x y z) of each node
	(map! (# (fn (% (!) +pw_w) (% (/ (!) +pw_w) +pw_h) (/ (!) (* +pw_w +pw_h)))) '() 0 (* +pw_w +pw_h 2)))
(defq pw_far (nums (dec +pw_w) (dec +pw_h) 1))

(assert-list-eq "an empty board: one at the start, and one more a step, along, up or through"
	(pw-says (# (+ 1 %0 %1 %2))) (pw-flood (pw-board 0) pw_far))
(assert-list-eq "a via that costs 3 is 4 steps"
	(pw-says (# (+ 1 %0 %1 (* %2 4)))) (pw-flood (pw-board 3) pw_far))

;a wall right across the one layer: over it by the other, two vias
(defun pw-walled (vias_cost)
	(defq pcb (pw-board vias_cost) x (n2q +pw_wall))
	(. (. pcb :get_layers) :add_line (Vec3-q x 0.0 0.0) (Vec3-q x (n2q (dec +pw_h)) 0.0) +pw_radius +pw_gap)
	pcb)
(assert-list-eq "a wall across the first layer is gone round by the second, and is not marked"
	(pw-says (# (cond
		((and (= %0 +pw_wall) (= %2 0)) 0)
		((and (> %0 +pw_wall) (= %2 0)) (+ 1 %0 %1 (* 2 3)))
		((+ 1 %0 %1 (* %2 3))))))
	(pw-flood (pw-walled 2) (nums (dec +pw_w) (dec +pw_h) 0)))

;across both there is no way: it ends, the far side as it was
(defq pw_shut (pw-walled 0) pw_x (n2q +pw_wall))
(. (. pw_shut :get_layers) :add_line (Vec3-q pw_x 0.0 1.0) (Vec3-q pw_x (n2q (dec +pw_h)) 1.0) +pw_radius +pw_gap)
(assert-list-eq "with no way through it ends, and nothing beyond is marked"
	(pw-says (# (if (< %0 +pw_wall) (+ 1 %0 %1 %2) 0))) (pw-flood pw_shut pw_far))
(. pw_shut :unmark_distances)
(assert-list-eq "and is wiped for the next" (pw-says (lambda (&ignore) 0)) (map (const identity) (get :nodes pw_shut)))

;it goes no further than its ends
(defq pw_near (pw-flood (pw-board 0) (nums 2 1 0)))
(assert-list-eq "once its end is marked it stops, no node marked past it" '(4 4)
	(list (elem-get pw_near (+ 2 +pw_w)) (reduce (const max) pw_near 0)))
