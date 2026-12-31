(report-header "Touches")

(import "lib/physics/touch.inc")
(import "lib/consts/numbers.inc")

;the ways a surface faces: up, a little tilted, and round to a wall
(defq tt_up (doubles +double_0 +double_1 +double_0) tt_tilt (doubles (const (n2d 0.3)) (const (n2d 0.95)) +double_0)
	tt_side (doubles +double_1 +double_0 +double_0) tt (Touches))

(defun tt-run (rows)
	; (tt-run rows) -> ((thing ...) ...)
	;what comes in of each touch, (time things ways)
	(map (lambda ((at things &optional ways)) (. tt :update at things ways)) rows))

;a sound only as a new thing comes in, never as one goes
(assert-list-eq "the sand comes in, a little tilted nothing, a stone, another, off the stones a moment, let go of them, and back on one"
	'((:rock) () (5) (7) () () (5)) (tt-run (list (list 0 '(:rock) (list tt_up)) (list 32000 '(:rock) (list tt_tilt))
		(list 48000 '(:rock 5) (list tt_up :nil)) (list 80000 '(:rock 5 7) (list tt_up :nil :nil)) (list 280000 '(:rock) (list tt_up))
		(list 480000 '(:rock) (list tt_up)) (list 496000 '(:rock 5) (list tt_up :nil)))))
(assert-list-eq "slid round into a wall, the rock again, touching nothing, all let go of, the wall again" '((:rock) () () (:rock))
	(tt-run (list (list 512000 '(:rock) (list tt_side)) '(528000 ()) '(900000 ()) (list 916000 '(:rock) (list tt_side)))))

;things with no way, as rocks in space, each by its number
(defq tt (Touches 100000))
(assert-list-eq "two at once, one let go of, back inside its hold, off again, and back past its hold" '((3 9) () () () (9))
	(tt-run '((0 (3 9)) (50000 (3)) (90000 (3 9)) (180000 (3)) (200000 (3 9)))))
