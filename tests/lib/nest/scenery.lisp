;assures lib/nest/scenery
(report-header "What stands still, as a shader and a physics have it")
(import "lib/nest/scenery.inc")

(defun tc-at (x y z)
	; (tc-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defq tc_world (Scenery 100) tc_block (. tc_world :shape (nest-shape (nest-part +nest_kind_box 1 '(1 2 3)))) tc_ball (. tc_world :shape (nest-shape (nest-part +nest_kind_ball 2 '(1) '(5 0 0)))) tc_met (list))
(assert-eq "nothing has no box" :nil (. tc_world :box))
(.-> tc_world (:put tc_block (tc-at 10 0 0)) (:put tc_ball (tc-at 0 0 0) :turn (quat-axis-angle (tc-at 0 1 0) +double_pi) :big 2 :stuff 9) (:lamp (tc-at 0 50 0) 7 3 100))
(bind '(tc_lo tc_hi) (. tc_world :box))
(assert-list-eq "the box round all is of each as it is turned and as big as it is" '(-12.0 -2.0 -3.0 11.0 2.0 3.0) (map (const n2q) (cat tc_lo tc_hi)))
(. tc_world :solids 1 (lambda (region at turn) (push tc_met (list (first region) (map! (const n2q) (list region) 1 -1) (map (const n2q) at)))))
(assert-eq "it is met where it is seen" (str '((:box (1.0 2.0 3.0) (10.0 0.0 0.0)) (:sphere (2.0) (-10.0 0.0 0.0)))) (str tc_met))
(defq tc_sent (. tc_world :sent)
	tc_run (lambda (run) (map! (const n2i) (list tc_sent) (* run +nest_run_size) (* (inc run) +nest_run_size))))
(assert-list-eq "a run each has its rows, two things three of them, and what moves none" '(3 1 0) (map (# (second (tc_run %0))) (list +nest_in_still +nest_in_lamps +nest_in_moves)))
(assert-list-eq "a thing's shape is past those that are the author's, a lamp's is what it is of" '(100 7)
	(map (# (n2i (elem-get tc_sent (+ (last (tc_run %0)) +nest_thing_shape)))) (list +nest_in_still +nest_in_lamps)))
(assert-list-eq "each is of what it is said to be, or 0, what its shape says" '(0 9)
	(map (# (n2i (elem-get tc_sent (+ (last (tc_run +nest_in_still)) (* %0 +nest_thing_size) +nest_thing_stuff)))) '(0 1)))
