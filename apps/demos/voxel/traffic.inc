;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the traffic of a city with no end to it, ./scenes.inc: cars on the left of
; its roads, that keep off the one ahead, stop for the signal in the middle of
; a crossing, and go straight on there or turn left, so no way over a crossing
; goes through another that has its turn. Each is put where it goes and moves
; what it meets, (. tumble :drive), ./tumble.inc.
;
; A car is on a lane: a way, 0 along x, 1 against z, 2 against x and 3 along
; z, each the last turned left, and which of the roads that go so. How far on
; it is, is from where the world goes round, so the crossings of any lane are
; at 0, 1, 2 and so on times how far apart the plots are.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "./stander.inc")
(import "./clock.inc")

;the shapes of it, after those of the clock: a signal as one road has its turn, as that ends
;and with none, and the cars, one for each of *car_coats*
(enums +traffic +clock_shapes
	(enum signal_go signal_wait signal_stop car))
;what is kept of a car: what is seen of it, how fast it goes for what it meets, its lane, how far
;on, how fast, the most it likes to go, how much faster it gets a second, does it turn left at the
;next crossing, and the crossing it is on its way round, else :nil
(enums +car 0
	(enum thing vel way road at speed top gains left bend))

(defq
	*car_coats* (list +vox_mat_coat_red +vox_mat_coat_white +vox_mat_coat_blue +vox_mat_coat_yellow
		+vox_mat_coat_dark +vox_mat_coat_silver +vox_mat_coat_green)
	;half how long a car is, how high and how wide, for what it meets
	*car_half* (map (const n2d) '(9 3.4 3.6))
	;how big a plot is, how far all go round, and how many ways and lanes there are
	+road_plot (n2d +vox_plot_big) +road_round (n2d (* +vox_plots +vox_plot_big)) +road_ways 4 +road_lanes (* +road_ways +vox_plots)
	;how far a lane is from the middle of its road; and from the middle of a crossing how far
	;back a car stops for it, where one that turns begins to, and where all are over it
	+lane_out (n2d 8) +cross_stop (n2d 50) +cross_near (n2d (/ +vox_road_wide 2)) +bend_from (- +cross_stop +cross_near) +cross_over (+ +cross_stop +cross_near)
	;how big round a turn is, and how long
	+bend_big (- +cross_near +lane_out) +bend_long (* +bend_big +double_hpi)
	;how many cars there are to a lane, how fast the slowest and the quickest like to go, and any round a
	;turn, how far off one slows for that, and how many turn
	+lane_cars 5 +car_slow (n2d 42) +car_quick (n2d 60) +car_bends (n2d 22) +bend_ahead (n2d 40) +car_lefts (n2d 0.3)
	;how quick a car gets up to that, how hard it stops with ease, and the hardest; how long after the one ahead
	;it likes to be, and how near to it, in time and in how far
	+car_pulls (n2d 24) +car_stops (n2d 32) +car_hard (n2d -90) +car_after (n2d 0.9) +car_apart +double_5 +car_long (n2d 18) +car_least +double_1/2
	+car_eases (* +double_2 (sqrt (* +car_pulls +car_stops)))
	;how long a road has its turn, how long that is ending, and how long till the other has; how
	;many cars there is room for from one crossing to the next, and how far off one looks at that
	+signal_go +double_5 +signal_wait +double_1 +signal_half +double_8 +block_cars 3 +cross_ahead (n2d 110)
	;of how many cars one looks about it each frame, and the most time a frame is
	+car_looks 4 +traffic_dt +double_1/10
	;how much further out than a car is what sleeps by it is woken
	+car_wakes +double_4
	;the x and the z of each way
	*way_x* (doubles +double_1 +double_0 +double_-1 +double_0) *way_z* (doubles +double_0 +double_-1 +double_0 +double_1))

(defun car-shape (coat &optional lamps)
	; (car-shape mat [:t]) -> shape
	;a car that faces along x, on the ground, its hubs bright in tyres that are not, with lamps that
	;come on by night if said
	(defq part (lambda (kind stuff size at &optional turn) (nest-part kind stuff size at :nil :nil turn))
		axle (# (part +nest_kind_rod %1 %2 (list %0 1.7 0) (quat-axis-angle (const (doubles +double_1 +double_0 +double_0)) +double_hpi))))
	(apply (const nest-shape) (cat (list (part +nest_kind_box coat '(9 1.5 3.6) '(0 2.9 0)) (part +nest_kind_box +vox_mat_window '(4.6 1.1 3) '(-0.6 5.4 0))
			(part +nest_kind_box coat '(4.2 0.25 3) '(-0.6 6.7 0)) (axle -5.6 +vox_mat_tyre '(1.7 3.9)) (axle 5.6 +vox_mat_tyre '(1.7 3.9))
			(axle -5.6 +vox_mat_chrome '(0.95 4.05)) (axle 5.6 +vox_mat_chrome '(0.95 4.05)))
		(if lamps (list (part +nest_kind_box +vox_mat_head_lamp '(0.2 0.4 3) '(9 3.4 0)) (part +nest_kind_box +vox_mat_tail_lamp '(0.2 0.4 3) '(-9 3.4 0))) '()))))

(defun signal-shape (along across)
	; (signal-shape mat mat) -> shape
	;a signal on its post, with that lamp for those who come along x, and that for those along
	;z: red the top one, green the low one
	(defq up (# (case %0 (+vox_mat_signal_red 21) (+vox_mat_signal_amber 18.5) (:t 16)))
		lamp (# (nest-part +nest_kind_rod %0 (list 0.9 2.3) (list 0 (up %0) 0) :nil :nil (quat-axis-angle %1 +double_hpi))))
	(nest-shape (nest-part +nest_kind_cone +vox_mat_concrete_pale '(3 1 2.4) '(0 1 0)) (nest-part +nest_kind_rod +vox_mat_dark '(0.7 7) '(0 8 0))
		(nest-part +nest_kind_box +vox_mat_dark '(2 4.4 2) '(0 18.5 0)) (lamp along (const (doubles +double_0 +double_0 +double_1))) (lamp across (const (doubles +double_1 +double_0 +double_0)))))

(defq *traffic_shapes* (cat
	(map (lambda ((along across)) (list (signal-shape along across) :thing))
		(list (list +vox_mat_signal_green +vox_mat_signal_red) (list +vox_mat_signal_amber +vox_mat_signal_red) (list +vox_mat_signal_red +vox_mat_signal_red)))
	(map (# (list (car-shape %0 :t) :thing)) *car_coats*)))

(defun road-mod (a b)
	; (road-mod a b) -> double
	;what is left of a, from 0 up to b, that is over so many of b
	(- a (* b (floor (/ a b)))))

(defun road-middle (road)
	; (road-middle num) -> double
	;where the middle of a road is, of those that go one way or of those over them
	(- (* (n2d road) +road_plot) (const (/ +road_round +double_2))))

(defun road-over (way n)
	; (road-over way num) -> num
	;which road goes over a lane at its crossing n, and which crossing of a lane a road is at
	(if (or (= way 0) (= way 3)) n (% (- +vox_plots n) +vox_plots)))

(defun lane-left (way road n)
	; (lane-left way num num) -> (way road n)
	;the lane one that turns left at crossing n of a lane comes into, and at which of its crossings
	(defq to (logand (inc way) (const (dec +road_ways))))
	(list to (road-over way n) (road-over to road)))

(defun lane-place (way road at)
	; (lane-place way num double) -> (x z)
	;where one so far on along a lane is
	(defq to (logand (inc way) (const (dec +road_ways))) on (- at (const (/ +road_round +double_2)))
		off_x (elem-get *way_x* to) off_z (elem-get *way_z* to) middle (road-middle road))
	(list (+ (* on (elem-get *way_x* way)) (* middle (abs off_x)) (* +lane_out off_x))
		(+ (* on (elem-get *way_z* way)) (* middle (abs off_z)) (* +lane_out off_z))))

(defun bend-place (way road n turned)
	; (bend-place way num num angle) -> (x z)
	;where one so far round its turn left into a lane is, at crossing n of that
	(defq from (logand (dec way) (const (dec +road_ways))) ux (elem-get *way_x* from) uz (elem-get *way_z* from)
		lx (elem-get *way_x* way) lz (elem-get *way_z* way) over (road-middle (road-over way n)) middle (road-middle road)
		on (- (* +bend_big (sin turned)) +cross_near) off (- +cross_near (* +bend_big (cos turned))) along_x (/= lx +double_0)
		in (# (cond ((< %0 (const (/ +road_round +double_-2))) (+ %0 +road_round)) ((>= %0 (const (/ +road_round +double_2))) (- %0 +road_round)) (%0))))
	(list (in (+ (if along_x over middle) (* on ux) (* off lx))) (in (+ (if along_x middle over) (* on uz) (* off lz)))))

(defun signal-at (time road n way)
	; (signal-at seconds num num way) -> seconds
	;how long ago a lane last got its turn at a crossing of it. Those next to each other have it by turns
	(road-mod (+ time (* (n2d (+ (logand (+ road n) 1) (logand way 1))) +signal_half)) (const (* +double_2 +signal_half))))

(defclass Traffic (tumble &optional each_lane) :nil
	; (Traffic tumble [num]) -> traffic
	;the cars of a city, so many to a lane, and its signals, put among the things of a world
	(def this :tumble tumble :time +double_0 :cars (list) :lanes (list) :bends (fill (nums) (* +road_lanes +vox_plots) 0)
		:signals (list (list) (list)) :lit (list :nil :nil) :looks 0 :picks 0 :own 0)
	(times +road_lanes (push (get :lanes this) (list)))
	(times +road_lanes (defq lane (!))
		(times (ifn each_lane +lane_cars) (. this :car (/ lane +vox_plots) (% lane +vox_plots) (% (+ (* (!) (/ +vox_plots (ifn each_lane +lane_cars))) lane) +vox_plots))))
	(times +vox_plots (defq x (!))
		(times +vox_plots
			(defq at (doubles (road-middle x) +double_0 (road-middle (!))))
			(push (elem-get (get :signals this) (logand (+ x (!)) 1)) (. tumble :show +traffic_signal_stop at))
			(. tumble :wall (nums-add at (const (doubles +double_0 (n2d 11) +double_0))) (const (doubles +double_2 (n2d 11) +double_2)))))
	(def this :own (. tumble :count))
	(. this :signal_on)

	(defmethod :chance ()
		; (. traffic :chance) -> double
		;from 0 to 1, the next of as many as are asked for, the same each time a city is made
		(def this :picks (inc (get :picks this)))
		(rnd-hash-unit (rnd-hash (get :picks this) +vox_plots +road_lanes)))

	(defmethod :car (way road n)
		; (. traffic :car way num num)
		;one more, on its way from crossing n of a lane to the next
		(defq like (. this :chance) at (+ (* (n2d n) +road_plot) +cross_near +car_long (* (. this :chance) +double_8)) vel (doubles +double_0 +double_0 +double_0)
			coat (min (n2i (* (. this :chance) (const (n2d (length *car_coats*))))) (const (dec (length *car_coats*))))
			;a car is met by the box round it
			thing (. (get :tumble this) :drive (+ +traffic_car coat) (doubles +double_0 +double_0 +double_0)
				(list (list *car_half* (quat-unity) (doubles +double_0 (second *car_half*) +double_0))) :nil vel)
			car (list thing vel way road at +double_0 (+ +car_slow (* like (const (- +car_quick +car_slow)))) +double_0 (< (. this :chance) +car_lefts) :nil))
		(push (get :cars this) car)
		(push (elem-get (get :lanes this) (+ (* way +vox_plots) road)) car)
		(. this :put car))

	(defmethod :put (car)
		; (. traffic :put car)
		;what is seen of it put where it is, facing the way it goes, and how fast that is
		(enum-bind +car car thing vel way road at speed top gains left bend)
		(defq place (elem-get thing +tumbled_at) spin (elem-get thing +tumbled_spin) turned +double_0)
		(when bend
			(defq since (road-mod (+ at +cross_stop) +road_plot))
			(setq turned (max +double_0 (min +double_hpi (/ (- since (const (- +cross_over +bend_long))) +bend_big)))))
		(bind '(x z) (if bend (bend-place way road (% bend +vox_plots) turned) (lane-place way road at)))
		(elem-set place 0 x) (elem-set place 2 z)
		(defq facing (if bend (+ (* (n2d (dec way)) +double_hpi) turned) (* (n2d way) +double_hpi)))
		(stand-turn spin (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) facing))
		(elem-set spin +whirl_y (if bend (/ speed +bend_big) +double_0))
		(elem-set vel 0 (* speed (cos facing))) (elem-set vel 2 (neg (* speed (sin facing)))))

	(defmethod :room? (way road n)
		; (. traffic :room? way num num) -> :t | :nil
		;is there room for one more in a lane from its crossing n to the next, so none is left
		;stood on the crossing
		(defq from (- (* (n2d n) +road_plot) +cross_stop))
		(< (reduce (# (if (< (road-mod (- (elem-get %1 +car_at) from) +road_round) +road_plot) (inc %0) %0)) (elem-get (get :lanes this) (+ (* way +vox_plots) road)) 0) +block_cars))

	(defmethod :stop? (car n ahead)
		; (. traffic :stop? car num double) -> :t | :nil
		;is a car, so far off where it would, to stop for crossing n: not its turn, nor soon enough for it
		;to be over, or one before it still on its way round there, or no room beyond
		(enum-bind +car car way road speed left)
		(defq since (signal-at (get :time this) road n way))
		(cond
			((>= since (const (+ +signal_go +signal_wait))))
			((and (>= since +signal_go) (> ahead (/ (* speed speed) (const (* +double_2 +car_stops))))))
			((/= (elem-get (get :bends this) (+ (* (+ (* way +vox_plots) road) +vox_plots) n)) 0))
			(left (bind '(way road n) (lane-left way road n)) (not (. this :room? way road n)))
			((not (. this :room? way road n)))))

	(defmethod :look (car)
		; (. traffic :look car)
		;how much faster a car is to get, or slower: up to what it likes, less the nearer it is to
		;the one ahead or to where it stops, and the faster it comes up to that. The
		;intelligent driver model, Treiber, Hennecke and Helbing, 2000
		(enum-bind +car car way road at speed top left bend)
		(defq on (+ at +cross_stop) since (road-mod on +road_plot) ahead (- +road_plot since) near +road_round their +double_0
			want (if (or bend (and left (or (< since +bend_from) (< ahead +bend_ahead)))) +car_bends top)
			held (# (defq apart (+ +car_apart (max +double_0 (* speed (+ +car_after (/ (- speed %1) +car_eases))))) k (/ apart (max +car_least %0))) (* k k)))
		(each (lambda (other)
				(defq off (road-mod (- (elem-get other +car_at) at) +road_round))
				(when (< +double_0 off near) (setq near off their (elem-get other +car_speed))))
			(elem-get (get :lanes this) (+ (* way +vox_plots) road)))
		(defq hold (held (- near +car_long) their) k (/ speed want))
		(when (< ahead +cross_ahead)
			(if (. this :stop? car (% (inc (n2i (floor (/ on +road_plot)))) +vox_plots) ahead) (setq hold (max hold (held ahead +double_0)))))
		(elem-set car +car_gains (max +car_hard (* +car_pulls (- +double_1 (* k k k k) hold)))))

	(defmethod :go (car dt)
		; (. traffic :go car dt)
		;a car on by dt, into the lane it turns to if it does
		(enum-bind +car car way road at speed gains left bend)
		(defq fast (max +double_0 (+ speed (* gains dt))) on (* (+ speed fast) +double_1/2 dt))
		(elem-set car +car_speed fast)
		(when (> on +double_0)
			(defq was (road-mod (+ at +cross_stop) +road_plot) since (+ was on) at (road-mod (+ at on) +road_round) lanes (get :lanes this) bends (get :bends this) lane (+ (* way +vox_plots) road)
				;the crossing it is at or was last over
				n (% (n2i (floor (/ (+ at +cross_stop) +road_plot))) +vox_plots) cross (+ (* lane +vox_plots) n))
			(elem-set car +car_at at)
			(cond
				;by where it would have stopped, and those behind it are to wait if it turns
				((>= since +road_plot) (if left (elem-set bends cross 1)))
				((and left (not bend) (< was +bend_from) (<= +bend_from since))
					(bind '(to_way to_road to_n) (lane-left way road n))
					(elem-set lanes lane (filter (# (nql %0 car)) (elem-get lanes lane)))
					(push (elem-get lanes (+ (* to_way +vox_plots) to_road)) car)
					(elem-set car +car_way to_way) (elem-set car +car_road to_road) (elem-set car +car_bend (+ (* cross +vox_plots) to_n))
					(elem-set car +car_at (road-mod (+ (* (n2d to_n) +road_plot) (- +cross_near +bend_long) (- since +bend_from)) +road_round)))
				((and (< was +cross_over) (<= +cross_over since))
					(when bend
						(elem-set bends (/ bend +vox_plots) 0)
						(elem-set car +car_bend :nil))
					(elem-set car +car_left (< (. this :chance) +car_lefts))))
			(. this :put car)))

	(defmethod :signal_on ()
		; (. traffic :signal_on)
		;the signals of each half of the crossings as their turns are, if that is not as they were
		(each (lambda (signals was)
				(defq along (signal-at (get :time this) (!) 0 0) across (signal-at (get :time this) (!) 0 1) now (min along across)
					lit (cond ((< now +signal_go) +traffic_signal_go) ((< now (const (+ +signal_go +signal_wait))) +traffic_signal_wait) (+traffic_signal_stop))
					turn (if (< across along) 1 0) as (+ (* lit 2) turn))
				(unless (eql as was)
					(elem-set (get :lit this) (!) as)
					(defq tumble (get :tumble this) turn (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* (n2d turn) +double_hpi)))
					(each (lambda (thing)
							(. tumble :seen_as thing lit)
							(stand-turn (elem-get thing +tumbled_spin) turn))
						signals)))
			(get :signals this) (get :lit this)))

	(defmethod :step (dt)
		; (. traffic :step dt) -> traffic
		;all of it on by dt, a double, before the physics is: each car goes on every frame, and
		;looks about it every +car_looks
		(when (> dt +double_0)
			(defq dt (min dt +traffic_dt) looks (get :looks this) tumble (get :tumble this) loose (> (. tumble :count) (get :own this)))
			(def this :time (+ (get :time this) dt) :looks (% (inc looks) +car_looks))
			(. this :signal_on)
			(each (lambda (car)
					(when (= (% (!) +car_looks) looks)
						(. this :look car)
						(if loose (. tumble :rouse_in (first car) (slice (elem-get (first car) +tumbled_spin) +whirl_turn_first +whirl_size) +car_wakes)))
					(. this :go car dt))
				(get :cars this))
			(. tumble :carried))
		this))
