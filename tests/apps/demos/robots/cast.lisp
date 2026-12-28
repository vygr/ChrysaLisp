;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; tests: apps/demos/robots/cast.inc, a race of the squad as it is said to those
; that watch it
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(report-header "Apps/Demos/Robots: a race said")
(import "apps/demos/robots/looks.inc")
(import "apps/demos/robots/cast.inc")
(import "lib/nav/race_plan.inc")

(defq rc_course (course-plan "elm" 0) rc_race (Race (Squad rc_course (list (list +crew_crab) (list +crew_roller))) 1) rc_them (get :runners (get :squad rc_race))
	rc_dt (const (/ +double_1 (n2d 60)))
	rc_watch (watch-open "tests robots cast") rc_cast (Cast rc_watch "code") rc_mbox (mail-mbox) rc_reader (watch-reader)
	;what was said since, heard as it is heard
	rc_heard (lambda () (defq out (list))
		(while (mail-poll (list rc_mbox)) (setq out (cat out (second (watch-read rc_reader (mail-read rc_mbox))))))
		out)
	rc_of (lambda (kind things) (filter (# (eql (first %0) kind)) things)))
;the map: a square a piece, all of it in its size, and where its corner is
(bind '(rc_plan rc_x rc_z) (course-map rc_course))
(assert-eq "the map has a square for each piece" (length rc_course) (length (elem-get rc_plan +race_plan_layers)))
(defq rc_most (map! (const n2q) (list rc_plan) +race_plan_w (inc +race_plan_h)))
(assert-true "each of them inside it" (every (lambda (layer) (every (lambda ((x z)) (and (<= 0.0 x (first rc_most)) (<= 0.0 z (second rc_most)))) (partition (last layer) 2))) (elem-get rc_plan +race_plan_layers)))
(watch-join (elem-get rc_watch +watch_state_mbox) rc_mbox)
(watch-poll rc_watch)
(. rc_race :step rc_dt)
(. rc_cast :step rc_dt "elm" rc_course rc_race 1 600 (list (. (first rc_them) :place)))
(task-sleep 100000)
(defq rc_said (rc_heard) rc_start (first (rc_of :race_start rc_said)) rc_frame (first (rc_of :race rc_said)))
(assert-list-eq "a race begun: its course, its laps, who is looked at and its code" '("elm" 1 1 "code-1")
	(list (elem-get rc_start +race_start_name) (elem-get rc_start +race_start_laps) (elem-get rc_start +race_start_look) (elem-get rc_start +race_start_code)))
(assert-list-eq "who is in it" (map (# (first (elem-get +crew_frames %0))) (list +crew_crab +crew_roller)) (map (const first) (elem-get rc_start +race_start_cars)))
(defq rc_terms (elem-get rc_start +race_start_terms) rc_own (elem-get rc_terms (inc (find :own rc_terms))))
(assert-list-eq "a frame of it has them all, and the time of day" '(2 600) (list (length (elem-get rc_frame +race_frame_cars)) (elem-get rc_frame +race_frame_day)))
(assert-true "each a racer whole, with as much of its own as there are names for it" (every (# (and (= (length %0) +racer_size) (= (length (elem-get %0 +racer_own)) (length rc_own)))) (elem-get rc_frame +race_frame_cars)))
(assert-list-eq "one is first and one second" '(1 2) (sort (map (# (elem-get %0 +racer_place)) (elem-get rc_frame +race_frame_cars)) (const -)))
(defq rc_other (first (elem-get rc_frame +race_frame_others)) rc_first (first (elem-get rc_frame +race_frame_cars)))
(assert-list-eq "a drone where one of them is, is there on the map too" (list (elem-get rc_first +racer_x) (elem-get rc_first +racer_z) +drone_argb) rc_other)
;what is counted of one is told
(. (first rc_them) :count +tally_shots)
(. (first rc_them) :count +tally_shots)
(. rc_cast :step +double_1 "elm" rc_course rc_race 1 600 (list))
(. rc_cast :step rc_dt "elm" rc_course rc_race 1 600 (list))
(task-sleep 100000)
(setq rc_said (rc_heard))
(assert-list-eq "in the time of one frame one is said, and the race is not begun again" '(1 0) (list (length (rc_of :race rc_said)) (length (rc_of :race_start rc_said))))
(assert-eq "two shots of it" 2 (elem-get (elem-get (first (elem-get (first (rc_of :race rc_said)) +race_frame_cars)) +racer_own) (find "shots" rc_own)))
;another race is another
(. rc_race :again)
(. rc_cast :step rc_dt "elm" rc_course rc_race 1 600 (list))
(task-sleep 100000)
(assert-eq "another race has a code of its own" "code-2" (elem-get (first (rc_of :race_start (rc_heard))) +race_start_code))
(watch-close rc_watch)
