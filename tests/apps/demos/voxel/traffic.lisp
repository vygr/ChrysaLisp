;assures apps/demos/voxel/traffic
(report-header "Voxel's traffic: on the left of its roads, off each other, and never stood for good")
(import "apps/demos/voxel/scenes.inc")
(import "./set_kit.inc")

(defq +vt_dt (recip (n2d 30)) +vt_near (n2d 0.01) vt_shapes (cat *works_shapes* *castle_shapes* *clock_shapes* *traffic_shapes*)
	vt_tumble (Tumble vt_shapes) vt_city (. vt_tumble :scenery (scene-at +city_round 0 +city_round)))
(. vt_city :put (. vt_city :shape (nest-shape (nest-part +nest_kind_box 1 (list 640 20 640)))) (scene-at 0 -20 0))
(. vt_tumble :world vt_city :t)
(defq vt_traffic (Traffic vt_tumble) vt_cars (get :cars vt_traffic))
(assert-eq "so many cars to a lane" (* +road_lanes +lane_cars) (length vt_cars))

(defun vt-near? (a b)
	; (vt-near? (x z) (x z)) -> :t | :nil
	(every (# (< (abs (- %0 %1)) +vt_near)) a b))
;a turn left begins on the one lane and ends on the other, whichever they are
(defq vt_bends (list))
(each (lambda (way) (each (lambda ((road n))
		(bind '(to to_road to_n) (lane-left way road n))
		(push vt_bends (list (lane-place way road (- (* (n2d n) +road_plot) +cross_near)) (bend-place to to_road to_n +double_0))
			(list (lane-place to to_road (+ (* (n2d to_n) +road_plot) +cross_near)) (bend-place to to_road to_n +double_hpi))))
	'((1 2) (3 1) (4 6) (7 5)))) '(0 1 2 3))
(assert-true "a turn left is from a lane to a lane" (every (lambda ((a b)) (vt-near? a b)) vt_bends))

(defun vt-corners (car)
	; (vt-corners car) -> ((x z) ...)
	(bind '(x & z) (elem-get (first car) +tumbled_at))
	(defq turn (slice (elem-get (first car) +tumbled_spin) +whirl_turn_first +whirl_size))
	(map (lambda ((a b)) (bind '(dx & dz) (quat-vec3-rot turn (doubles (* a (first *car_half*)) +double_0 (* b (third *car_half*))))) (list (+ x dx) (+ z dz)))
		(list (list +double_1 +double_1) (list +double_1 +double_-1) (list +double_-1 +double_-1) (list +double_-1 +double_1))))
(defun vt-hit? (a b)
	; (vt-hit? ((x z) ...) ((x z) ...)) -> :t | :nil
	;is one box in another: no side of either has all of the other out past it
	(notany (lambda ((p q))
			(some (lambda (i)
					(bind '(x0 z0) (elem-get p i)) (bind '(x1 z1) (elem-get p (logand (inc i) 3)))
					(defq side (# (- (* (- x1 x0) (- (second %0) z0)) (* (- z1 z0) (- (first %0) x0)))) in (side (elem-get p (logand (+ i 2) 3))))
					(every (# (<= (* in (side %0)) +double_0)) q)) '(0 1 2 3)))
		(list (list a b) (list b a))))

;two boxes, the one turned an eighth, whose corner is in the other, and is not
(defun vt-box (x turned)
	; (vt-box num angle) -> ((x z) ...)
	(map (lambda (i) (defq to (+ turned (* (n2d i) +double_hpi))) (list (+ (n2d x) (* +double_10 (cos to))) (* +double_10 (sin to)))) '(0 1 2 3)))
(assert-list-eq "what is in another is told from what is by it" '(:t :nil :nil)
	(map (# (vt-hit? (vt-box 0 (/ +double_hpi +double_2)) (vt-box %0 +double_0))) '(16 18 40)))

;two minutes of it
(defq vt_hits 0 vt_still (map (lambda (_) +double_0) vt_cars) vt_longest +double_0 vt_red 0 vt_turned 0)
(times 3600
	(defq was (map (# (list (elem-get %0 +car_at) (elem-get %0 +car_way) (elem-get %0 +car_road))) vt_cars) time (get :time vt_traffic))
	(. vt_traffic :step +vt_dt)
	(each (lambda (car (at way road))
			(defq i (!) now (elem-get car +car_at) since (road-mod (+ at +cross_stop) +road_plot))
			(elem-set vt_still i (if (> (elem-get car +car_speed) +double_1) +double_0 (+ (elem-get vt_still i) +vt_dt)))
			(setq vt_longest (max vt_longest (elem-get vt_still i)))
			(cond
				((/= way (elem-get car +car_way)) (setq vt_turned (inc vt_turned)))
				((< (road-mod (+ now +cross_stop) +road_plot) since)
					;over where it stops for a crossing: never but in its turn
					(defq n (% (n2i (floor (/ (+ now +cross_stop) +road_plot))) +vox_plots))
					(if (>= (signal-at (+ time +vt_dt) road n way) (const (+ +signal_go +signal_wait +vt_dt))) (setq vt_red (inc vt_red))))))
		vt_cars was)
	(when (= (% (!) 6) 0)
		(defq corners (map (const vt-corners) vt_cars) spots (map (# (elem-get (first %0) +tumbled_at)) vt_cars))
		(each (lambda (a at) (defq i (!))
				(each! (lambda (b to)
						(and (< (abs (- (first at) (first to))) (const (n2d 20))) (< (abs (- (third at) (third to))) (const (n2d 20))) (vt-hit? a b) (setq vt_hits (inc vt_hits))))
					(list corners spots) (inc i) -1))
			corners spots)))
(assert-eq "no car is ever in another" 0 vt_hits)
(assert-eq "none goes over a crossing but in its turn" 0 vt_red)
(assert-true "some turn" (> vt_turned 50))
(assert-true "none is stood for a minute" (< vt_longest (const (n2d 60))))

;a ball on the road ahead of one that is between crossings, and going well
(defq vt_car (some (# (defq since (road-mod (+ (elem-get %0 +car_at) +cross_stop) +road_plot))
		(and (> (elem-get %0 +car_speed) (const (n2d 30))) (< +cross_over since (const (n2d 110))) (not (elem-get %0 +car_left)) %0)) vt_cars))
(assert-true "one is going well between crossings" vt_car)
(when vt_car
	(defq vt_way (vec-norm (cat (elem-get vt_car +car_vel))) vt_from (nums-add (elem-get (first vt_car) +tumbled_at) (nums-add (nums-scale vt_way (const (n2d 24))) (scene-at 0 6 0)))
		vt_ball (. vt_tumble :put +works_steel (cat vt_from) :nil (scene-at 0 0 0)))
	(times 45 (. vt_traffic :step +vt_dt) (. vt_tumble :step +vt_dt))
	(assert-true "what is on the road is knocked along it" (> (nums-dot vt_way (nums-sub (elem-get vt_ball +tumbled_at) vt_from)) +double_5)))
