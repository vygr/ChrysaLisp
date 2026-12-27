(report-header "Robots' battle grounds: a net of a course's pieces, half of it the other half turned round, and the ways over it")

(import "apps/demos/robots/ways.inc")

(assert-eq "a battle ground of a name and a grade is the same every time" (str (arena-plan "first light" 2)) (str (arena-plan "First  Light" 2)))
(assert-true "and another of another grade, or another name" (and (nql (str (arena-plan "first light" 2)) (str (arena-plan "first light" 3)))
	(nql (str (arena-plan "first light" 2)) (str (arena-plan "second light" 2)))))
(assert-list-eq "what is played on is one or the other" (list +kind_gate :t) (list (first (first (ground-plan +mode_race "elm" 1)))
	(eql (str (ground-plan +mode_battle "elm" 1)) (str (arena-plan "elm" 1)))))

;every grade of a few names, each with what is on each of its squares
(defq ar_plans (apply (const cat) (map (lambda (name) (map! (lambda () (arena-plan name (!))) '() 0 +grades)) '("elm" "oak" "ash")))
	ar-on (lambda (plan east north) (some (# (and (= (elem-get %0 +piece_east) east) (= (elem-get %0 +piece_north) north) %0)) plan)))
(assert-true "one is the same from either end: what is opposite a square is of its kind, as hard and as high, turned right round, and the other side's if it is held"
	(every (lambda (plan)
		(every (lambda (piece)
			(enum-bind +piece piece kind seed hard held state east north way level rise)
			(defq other (ar-on plan (- +arena_east east) (- +arena_north north)))
			(if (eql other piece) (= held 0)
				(and other (= (elem-get other +piece_kind) kind) (= (elem-get other +piece_hard) hard) (= (elem-get other +piece_level) level) (= (elem-get other +piece_way) (way-back way))
					(= (+ held (elem-get other +piece_held)) (if (= held 0) 0 (+ +held_from +held_from 1)))))) plan)) ar_plans))
(assert-true "each has the two bases, one held by each side"
	(every (lambda (plan) (every (const eql) (sort (map (# (elem-get %0 +piece_held)) (filter (# (= (first %0) +kind_base)) plan)) (const -)) (list +held_from (inc +held_from)))) ar_plans))
(assert-true "and light by night" (every (# (nempty? (arena-lamps %0))) ar_plans))

(defq ar_look (doubles +double_0 +double_0 +double_1) ar_one (Arena "oak" 2) ar_grounds (list ar_one (Arena "ash" 4))
	ar-mid (# (piece-middle (elem-get (get :pieces %0) %1))) ar-stands (# (filter (lambda (i) (/= (first (elem-get (get :pieces %0) i)) +kind_block)) (map! (const !) '() 0 (length (get :pieces %0))))))
(assert-true "there is a way from any square of it that is not to hide behind to any other, with no jump along it, and it ends in that square"
	(every (lambda (arena)
		(defq stands (ar-stands arena))
		(every (lambda (from)
			(defq to (elem-get stands (% (+ (* from 7) 5) (length stands))))
			(bind '(route far) (. arena :route (ar-mid arena from) ar_look (ar-mid arena to)))
			(defq long (course-long route) was (course-at route +double_0) steps (n2i (* long +double_2)))
			(and (< +double_0 far +piece_long) (< (vec-dist (course-at route (- long +piece_half)) (ar-mid arena to)) +double_2)
				(some! (lambda () (defq at (course-at route (* (n2d (!)) +double_1/2)) ok (< (vec-dist at was) +double_1)) (setq was at) ok) '() :t 0 steps))) stands)) ar_grounds))
(assert-true "each square of a way is next to the last, by the side it was left by"
	(every (lambda (arena)
		(bind '(route &ignore) (. arena :route (graph-place (get :nodes arena) (first +base_nodes)) ar_look (graph-place (get :nodes arena) (second +base_nodes))))
		(every (lambda (a b) (= (+ (abs (- (elem-get a +piece_east) (elem-get b +piece_east))) (abs (- (elem-get a +piece_north) (elem-get b +piece_north)))) 1))
			(slice route 0 -2) (slice route 1 -1))) ar_grounds))
;a ground with a way across by the row of nodes before the bases', as long as by the bases' own
(defq ar_round (some (lambda (name) (defq arena (Arena name 0)) (and (. arena :piece 1 2) (. arena :piece 3 2) arena)) '("elm" "oak" "ash" "first light" "yew" "fir" "bay")))
(assert-list-eq "of two ways as long one goes on by that it looks along, not turning round" (list +way_north +way_back)
	(map (lambda (look) (elem-get (first (first (. ar_round :route (piece-middle (. ar_round :piece 0 1)) look (piece-middle (. ar_round :piece 4 1))))) +piece_way))
		(list ar_look (vec-scale ar_look +double_-1))))
(bind '(ar_rows ar_solids) (. ar_one :rows (first (. ar_one :route (ar-mid ar_one 0) ar_look (graph-place (get :nodes ar_one) 7)))))
(assert-true "a way has rows for the kernels, and what stands in it" (and (nempty? ar_rows) (nempty? ar_solids)))
(assert-list-eq "a place is over a square" '(2 3) (square-of (const (doubles (n2d 17) +double_0 (n2d 23)))))
