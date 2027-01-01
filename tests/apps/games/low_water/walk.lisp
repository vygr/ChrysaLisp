(import "apps/games/low_water/walk.inc")
(import "./rooms.inc")

(report-header "Low Water: a sector walked, its walls slid along, its stairs climbed, its gate")

(defq +tl_step (/ 1d 60d) +tl_pace 3.5d +tl_near 0.1d tl_walk (walk-make tl_plan))

(defun tl-go (vx vz seconds)
	; (tl-go vx vz seconds) -> (x z feet)
	;on so fast for so many seconds
	(times (* seconds 60) (walk-step tl_walk vx vz +tl_step))
	(push (walk-place tl_walk) (elem-get tl_walk +walk_state_feet)))

(defun tl-near? (got &rest want)
	; (tl-near? (num ...) num ...) -> :t | :nil
	;each a fixed, near enough: what meets a wall is put out of it the step
	;after, so it is a step into it while it pushes
	(every (# (< (abs (- %0 (n2d %1))) +tl_near)) got want))

(assert-true "it starts at its start" (tl-near? (tl-go 0d 0d 1) 3.0 -18.0 0.0))
(assert-true "a wall stops it, its own width off" (tl-near? (tl-go (neg +tl_pace) 0d 2) 1.8 -18.0 0.0))
(assert-true "it slides along the wall, past where its tiles join, to the next"
	(tl-near? (tl-go (neg +tl_pace) +tl_pace 3) 1.8 -10.8 0.0))
(assert-true "and back into the other corner" (tl-near? (tl-go (neg +tl_pace) (neg +tl_pace) 4) 1.8 -19.2 0.0))
;along z = -15, a crate at x 6, then the stairs from x 7.5
(tl-go 0d +tl_pace 1)
(assert-true "a crate stops it" (tl-near? (slice (tl-go +tl_pace 0d 2) 0 1) 4.75))
(setq tl_walk (walk-make tl_plan))
(tl-go 4d 0d 3)
(assert-true "the side of the walkway is too high to step onto" (tl-near? (tl-go 0d 3d 2) 15.0 -16.8 0.0))
(setq tl_walk (walk-make tl_plan))
(tl-go 3d 0d 2)
(assert-true "its stairs are climbed, one at a time, and off the end it falls to the floor"
	(every (lambda (got high) (tl-near? (slice got 2 3) high))
		(list (tl-go 0d 3d 1) (tl-go 3d 0d 1) (tl-go 3d 0d 1) (tl-go 3d 0d 1))
		'(0.4 0.8 1.2 0.0)))
;the gate, at column 3 and row 3
(setq tl_walk (walk-make tl_plan))
(tl-go 0d +tl_pace 3)
(tl-go +tl_pace 0d 1)
(defq tl_room (doubles 9d 1d -12d) tl_behind (doubles 9d 1d -6d))
(assert-eq "the gate shut is not seen through" :nil (walk-sees? tl_walk tl_room tl_behind))
(assert-true "along the room is" (walk-sees? tl_walk tl_room (doubles 18d 1d -12d)))
(defq tl_x (first (walk-place tl_walk)))
(tl-go (/ (- 9d tl_x) 2d) 0d 2)
(assert-true "nor walked through" (< (second (tl-go 0d +tl_pace 2)) -9.2d))
(walk-open tl_walk)
(assert-true "open it is both" (and (walk-sees? tl_walk tl_room tl_behind) (> (second (tl-go 0d +tl_pace 2)) -5d)))
