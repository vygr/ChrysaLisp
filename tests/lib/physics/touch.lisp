(report-header "Touches")

(import "lib/physics/touch.inc")
(import "lib/consts/numbers.inc")

;the ways a surface faces: up, a little tilted, and round to a wall
(defq tt_up (doubles +double_0 +double_1 +double_0) tt_tilt (doubles (const (n2d 0.3)) (const (n2d 0.95)) +double_0)
	tt_side (doubles +double_1 +double_0 +double_0) tt (Touches))

;a sound only as a new thing comes in, never as one goes
(assert-list-eq "the sand, first touched, comes in" '(:rock) (. tt :update 0 '(:rock) (list tt_up)))
(assert-list-eq "touched on, nothing comes" '() (. tt :update 16000 '(:rock) (list tt_up)))
(assert-list-eq "a little tilted, nothing" '() (. tt :update 32000 '(:rock) (list tt_tilt)))
(assert-list-eq "a stone as well, it comes" '(5) (. tt :update 48000 '(:rock 5) (list tt_up :nil)))
(assert-list-eq "still on it, nothing" '() (. tt :update 64000 '(:rock 5) (list tt_up :nil)))
(assert-list-eq "another stone, it comes" '(7) (. tt :update 80000 '(:rock 5 7) (list tt_up :nil :nil)))
(assert-list-eq "off the stones a moment, nothing" '() (. tt :update 280000 '(:rock) (list tt_up)))
(assert-list-eq "let go of them, nothing" '() (. tt :update 480000 '(:rock) (list tt_up)))
(assert-list-eq "and back on one, it comes again" '(5) (. tt :update 496000 '(:rock 5) (list tt_up :nil)))
(assert-list-eq "slid round into a wall, the rock comes again" '(:rock) (. tt :update 512000 '(:rock) (list tt_side)))
(assert-list-eq "along the wall, nothing" '() (. tt :update 528000 '(:rock) (list tt_side)))
(assert-list-eq "touching nothing, nothing" '() (. tt :update 528000 '()))
(assert-list-eq "all let go of, nothing" '() (. tt :update 900000 '()))
(assert-list-eq "the wall again, it comes" '(:rock) (. tt :update 916000 '(:rock) (list tt_side)))

;things with no way, as rocks in space, each by its number
(defq tt (Touches 100000))
(assert-list-eq "two at once, both come" '(3 9) (. tt :update 0 '(3 9)))
(assert-list-eq "one let go of before its hold, nothing" '() (. tt :update 50000 '(3)))
(assert-list-eq "and back inside its hold, nothing" '() (. tt :update 90000 '(3 9)))
(assert-list-eq "the one on, the other off, nothing" '() (. tt :update 180000 '(3)))
(assert-list-eq "back past its hold, it comes, not the one on" '(9) (. tt :update 200000 '(3 9)))
