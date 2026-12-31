(report-header "Fleet: the elevator's cars, apps/demos/fleet/lift.inc")

(import "apps/demos/fleet/lift.inc")
(import "././untrue_kit.inc")

(defun lt-cars (seconds)
	; (lt-cars seconds) -> ((run track below speed) ...)
	;those on the move near enough to be seen
	(filter (# (< +double_0 (third %0) (const (lift-below +lift_seen)))) (map! (# (lift-car (!) (n2d seconds))) '() 0 +lift_cars)))

;ten minutes of it, a second at a time
(defq lt_all (map! (# (lt-cars (!))) '() 0 600) lt_most 0 lt_near (const (n2d 100000)) lt_jump +double_0)
(each (lambda (cars)
		(setq lt_most (max lt_most (length cars)))
		;any two on the one track
		(each (lambda (a)
				(each (lambda (b)
						(and (/= (first a) (first b)) (= (second a) (second b))
							(setq lt_near (min lt_near (third a) (third b)))))
					cars))
			cars))
	lt_all)
(each (lambda (now next)
		(each (lambda ((run track below speed))
				(when (defq then (some (# (and (= (first %0) run) (= (second %0) track) %0)) next))
					(setq lt_jump (max lt_jump (abs (- (- below (third then)) (* +double_1/2 (+ speed (last then)))))))))
			now))
	(most lt_all) (rest lt_all))
(assert-list-eq "what is not so of ten minutes of it" '() (untrue
	"always one on the move" (every (const nempty?) lt_all)
	"three at once, and never more" (= lt_most 3)
	"two on one track kilometres down it" (> lt_near (const (n2d 5000)))
	"each as fast as it says" (< lt_jump +double_1/10)))

;one car through: up a track, in, and down the next
(assert-list-eq "it comes up the first track, goes down the second, and the next time round is another car" (list '(0 0) '(0 1) +lift_cars)
	(list (slice (lift-car 0 +double_-10) 0 2) (slice (lift-car 0 (const (n2d 50))) 0 2) (first (lift-car 0 (const (n2d 140))))))
(assert-true "slower as it nears, then it is in the station, and then down" (and (< +double_0 (last (lift-car 0 +double_-5)) (last (lift-car 0 +double_-10)))
	(= +double_0 (third (lift-car 0 (const (n2d 20))))) (< (last (lift-car 0 (const (n2d 50)))) +double_0)))

;one in or gone every fifteen seconds, each track taking its turn
(assert-list-eq "in, gone, in, gone" '(:up :down :up :down)
	(map (lambda (at)
			(cond
				((some (# (< +double_0 (last %0) (const (n2d 13)))) (lt-cars (- at 1))) :up)
				((some (# (< (const (n2d -13)) (last %0) +double_0)) (lt-cars (+ at 1))) :down)))
		'(150 165 180 195)))
(assert-list-eq "the tracks in turn" '(0 1 2 0) (map (# (second (lift-car (% %0 +lift_cars) (n2d (- (* %0 30) 5))))) '(6 7 8 9)))

;where one is: a corner of the stalk each, its nose up and its back out
(defq lt_frame (list (doubles +double_0 +double_0 +double_0) (quat-unity)))
(bind '(lt_at lt_turn) (lift-place 1 (const (n2d 1000)) lt_frame))
(bind '(& lt_out lt_aft) (quat-axes lt_turn))
(assert-list-eq "what is not so of a car's place" '() (untrue
	"the second track at half way round" (< (vec-dist lt_at (doubles (neg +lift_out) +double_0 (neg (+ +lift_dock (const (n2d 1000)))))) +double_1/10)
	"its back out from the stalk" (> (nums-dot lt_out (doubles +double_-1 +double_0 +double_0)) (const (n2d 0.999)))
	"and its tail down it" (> (nums-dot lt_aft (doubles +double_0 +double_0 +double_-1)) (const (n2d 0.999)))))

;a mooring: a car on the move, knocked loose, and its track shut to others
(defun lt-run (lift n)
	; (lt-run lift n) -> lift
	;so many seconds of it, ten steps to a second
	(times (* n 10) (. lift :step +double_1/10))
	lift)
(defq lt_lift (Lift 0))
(assert-true "it is on its way in as a battle starts" (and (. lt_lift :leaving?) (= (get :track lt_lift) 0) (< (get :speed lt_lift) +double_0)))
(lt-run lt_lift 30)
(assert-true "then it is in, and still, where it cannot be hit loose" (and (not (. lt_lift :leaving?)) (not (. lt_lift :cast_off))))
(def lt_lift :shut '(1))
(lt-run lt_lift 40)
(assert-list-eq "the next track shut, it waits, till its next leg on one that is not" '(:waiting :t :riding) (list (get :state lt_lift) (= (get :below lt_lift) +double_0)
	(progn (def lt_lift :shut '()) (lt-run lt_lift 60) (get :state lt_lift))))
(assert-list-eq "on the stalk it is knocked loose, but the once" '(:t :nil) (list (if (. lt_lift :cast_off) :t) (. lt_lift :cast_off)))
(bind '(lt_vel lt_spin) (. lt_lift :thrown (. lt_lift :place lt_frame)))
(bind '(& lt_out lt_aft) (quat-axes (second (. lt_lift :place lt_frame))))
(assert-true "off it, and on as it went" (and (>= (nums-dot lt_vel lt_out) +lift_thrown) (> (abs (- (nums-dot lt_vel lt_aft) (get :speed lt_lift))) +double_-1)))
(lt-run lt_lift 200)
(assert-list-eq "it is on no timetable then, and a new one is, once it has gone" '(:away :riding) (list (get :state lt_lift)
	(progn (. (. lt_lift :gone) :renewed) (lt-run lt_lift 150) (get :state lt_lift))))
