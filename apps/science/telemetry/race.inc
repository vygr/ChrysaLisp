;a race shown as it is run: the map of its circuit, Drive's own, its plan
;drawn by lib/nav/race_plan.inc with each car a dot on it, eased between the
;frames it is said in; the traces of the car looked at, a scene of
;lib/motion; and how its times are written

(import "lib/nav/race_plan.inc")
(import "lib/nav/race_records.inc")
(import "./draw.inc")

;the map of a race, (map-make); the traces of a car, (traces-make); and a
;sample of a car, what they are of
(enums +car_map 0
	(enum plan fit cars when dirty others))
(enums +car_traces 0
	(enum stage width height speed brakes lane pace across zeros words dirty kmh off marks))
(enums +car_sample 0
	(enum ms kmh lane pace across braking))

(defq
	;a lap's sectors, that a race times, the tower's s1 to s3
	+lap_sectors 3
	;the map's margin; a car's dot's rim, Drive's, and of the one looked
	;at, how much bigger that is; how long a car takes to move to where it
	;is said to be, microseconds, a frame's time
	+map_margin 10.0 +map_car_rim 0xff202020 +map_focus 1.6 +map_other 0.6 +map_ease 250000
	;the traces: how long back they go, ms, and the least they are as wide
	;as at a race's start, how many samples a car keeps;
	;the parts of the picture, speed, asks, across, and their colours
	+trace_ms 60000 +trace_least 5000 +trace_keep 260 +trace_left 44.0 +trace_right 8.0 +trace_gap 6.0 +trace_top 22.0
	+trace_speed 0xffffffff +trace_brake 0xffe04848 +trace_lane 0xff40d0d0 +trace_pace 0xffffb040
	+trace_across 0xff90ff60 +trace_least_kmh 100 +trace_least_across 30
	;when each part of Drive's day begins, minutes past midnight, as
	;(day-clock) of lib/gpu/day.inc has them
	+dawn_from 300 +day_from 420 +dusk_from 1140 +night_from 1260)

;;;;;;;;;;;;
; times
;;;;;;;;;;;;

(defun digits (n w)
	; (digits n w) -> str
	;n of w digits, noughts in front
	(defq s (str n))
	(while (< (length s) w) (setq s (cat "0" s)))
	s)

(defun lap-words (ms)
	; (lap-words ms) -> str
	;a lap's time, m:ss.sss, "" if none
	(if (<= ms 0) ""
		(cat (str (/ ms 60000)) ":" (digits (/ (% ms 60000) 1000) 2) "." (digits (% ms 1000) 3))))

(defun sector-times ()
	; (sector-times) -> times
	;a time each sector of a lap, ms, none yet
	(fill (list) +lap_sectors 0))

(defun lap-of (lap laps)
	; (lap-of lap laps) -> str
	;a lap of so many, or of a race of no laps, 0, the lap alone
	(if (> laps 0) (cat (str lap) "/" (str laps)) (str lap)))

(defun clock-words (ms)
	; (clock-words ms) -> str
	;a race's clock, m:ss.s
	(cat (str (/ ms 60000)) ":" (digits (/ (% ms 60000) 1000) 2) "." (str (/ (% ms 1000) 100))))

(defun day-words (minutes)
	; (day-words minutes) -> str
	;a race's time of day, hh:mm, and what of the day it is, Drive's day,
	;lib/gpu/day.inc's (day-clock): day 07:00 to 19:00, dusk to 21:00, night
	;to 05:00, dawn to 07:00
	(cat (digits (/ minutes 60) 2) ":" (digits (% minutes 60) 2) " "
		(cond ((< minutes +dawn_from) "night") ((< minutes +day_from) "dawn") ((< minutes +dusk_from) "day")
			((< minutes +night_from) "dusk") ("night"))))

(defun secs-words (ms)
	; (secs-words ms) -> str
	;a time, s.sss, nought and less than it too, a chart's range said
	(cat (if (< ms 0) "-" "") (str (/ (abs ms) 1000)) "." (digits (% (abs ms) 1000) 3)))

(defun gap-axis-words (ms)
	; (gap-axis-words ms) -> str
	;a gap on a chart's axis, never less than nought, the leader's
	(secs-words (max 0 ms)))

(defun gap-words (place ms)
	; (gap-words place ms) -> str
	;a car's gap to the leader, the leader its own, or to the car ahead,
	;less than nought when the one placed ahead is timed behind it
	(if (= place 1) "Leader" (cat (if (< ms 0) "-" "+") (secs-words (abs ms)))))

(defun long-words (metres)
	; (long-words metres) -> str
	;how long a way is, in metres till it is a kilometre
	(if (< metres 1000) (cat (str metres) " m")
		(cat (str (/ metres 1000)) "." (digits (/ (% metres 1000) 10) 2) " km")))

(defun race-terms (start)
	; (race-terms start) -> :nil | (key val ...)
	;what a race calls things, a +race_start of one that is not of cars
	(if (> (length start) +race_start_terms) (elem-get start +race_start_terms)))

(defun race-term (terms key &optional none)
	; (race-term terms key [none]) -> val
	(defq i (if terms (find key terms)))
	(if i (elem-get terms (inc i)) none))

(defun own-words (own)
	; (own-words own) -> (word ...)
	;the first of what a racer has of its own, in a car's sectors' place
	(slice (cat own (fill (list) +lap_sectors "")) 0 +lap_sectors))

;;;;;;;;;;;;
; the map
;;;;;;;;;;;;

(defun map-make (plan width height)
	; (map-make plan width height) -> map
	;the map of a race, Drive's: its plan, lib/nav/race_plan.inc, fitted into
	;width by height, (plan fit cars when dirty others), cars each (x0 y0 x1 y1),
	;metres on the plan, from where it was to where it was last said to
	;be, when the last was said, and the colours of the last of them, that
	;are not of the race
	(list plan (plan-fit plan width height +map_margin) (list) 0 :t (list)))

(defun map-plan-draw (race_map canvas)
	; (map-plan-draw race_map canvas)
	;the plan on the grid of its back, drawn the once for a race and a size
	(. canvas :fill 0)
	(plan-draw canvas (elem-get race_map +car_map_plan) (elem-get race_map +car_map_fit))
	(. canvas :swap +swap_write))

(defun map-u (race_map now)
	; (map-u race_map now) -> fixed
	;how far the cars are from where they were to where they were said to
	;be, 0.0 to 1.0
	(defq dt (- now (elem-get race_map +car_map_when)))
	(if (>= dt +map_ease) 1.0 (/ (n2q (/ (* dt 1000) +map_ease)) 1000.0)))

(defun map-cars (race_map cars others)
	; (map-cars race_map cars others)
	;each car, and each of the others there are, (x z argb), to go to where a frame says it is, a +racer, decimetres on
	;the plan, from where it is now
	(defq now (pii-time) u (map-u race_map now) olds (elem-get race_map +car_map_cars))
	(elem-set race_map +car_map_others (map (const last) others))
	(elem-set race_map +car_map_cars (map (lambda ((x z &ignore))
			(defq tx (/ (n2q x) 10.0) ty (/ (n2q z) 10.0))
			(cond
				((< (!) (length olds))
					(bind '(x0 y0 x1 y1) (elem-get olds (!)))
					(list (+ x0 (* (- x1 x0) u)) (+ y0 (* (- y1 y0) u)) tx ty))
				((list tx ty tx ty))))
		(cat (map (# (slice %0 +racer_x (inc +racer_angle))) cars) others)))
	(elem-set race_map +car_map_when now)
	(elem-set race_map +car_map_dirty :t))

(defun map-dots-draw (race_map canvas colours focus)
	; (map-dots-draw race_map canvas colours focus) -> :t | :nil
	;each car a dot of its colour, Drive's, where it is on its way, the one
	;looked at bigger and ringed white, over the rest, a black one ringed
	;white as Drive's own car is; :t if it drew, so while any
	;is on its way or something is new
	(defq u (map-u race_map (pii-time)))
	(when (or (elem-get race_map +car_map_dirty) (< u 1.0))
		(elem-set race_map +car_map_dirty :nil)
		(enum-bind +car_map race_map fit cars others)
		(defq racers (- (length cars) (length others)))
		(. canvas :fill 0)
		(defq dot (lambda (i)
			(bind '(x0 y0 x1 y1) (elem-get cars i))
			(defq mine (= i focus) colour (if (< i (length colours)) (elem-get colours i) +map_car_rim))
			(plan-dot canvas fit (+ x0 (* (- x1 x0) u)) (+ y0 (* (- y1 y0) u)) colour
				(if (or mine (colour-black? colour)) +colour_rim +map_car_rim) (if mine +map_focus 1.0))))
		(each (lambda ((x0 y0 x1 y1))
				(defq i (!))
				(cond
					((>= i racers) (plan-dot canvas fit (+ x0 (* (- x1 x0) u)) (+ y0 (* (- y1 y0) u)) (elem-get others (- i racers)) +map_car_rim +map_other))
					((/= i focus) (dot i)))) cars)
		(if (< focus racers) (dot focus))
		:t))

;;;;;;;;;;;;
; the traces
;;;;;;;;;;;;

(defun trace-figure (stage colour width)
	; (trace-figure stage colour width) -> figure
	(defq fig (Figure))
	(def fig :fig_stroke colour :fig_fill 0)
	(. fig :set_width width)
	(. stage :add_node fig)
	fig)

(defun traces-make (width height &optional terms)
	; (traces-make width height [terms]) -> traces
	;the traces of a car, (stage width height speed brakes lane pace across
	;zeros words dirty kmh off marks): its speed, the braking marked under it, what its
	;driver asks of its lane and its pedals, -1 to 1, and how far across the
	;road it is, plus to the left, each a strip of the picture; what these are
	;called and the least they are drawn to by the race's terms, a car's if none
	(bind '(steer_name pace_name across_name) (race-term terms :traces '("lane x" "pedals y" "across")))
	(defq stage (Rostrum width height))
	(nn-view-figure stage (nn-view-rect width height) +chart_back 0 0)
	(defq brakes (Figure))
	(def brakes :fig_fill +trace_brake :fig_stroke 0)
	(. stage :add_node brakes)
	(defq zeros (trace-figure stage +chart_grid 1.0)
		speed (trace-figure stage +trace_speed 1.5) lane (trace-figure stage +trace_lane 1.5)
		pace (trace-figure stage +trace_pace 1.5) across (trace-figure stage +trace_across 1.5)
		h (n2q height) words (list
			(nn-view-words stage "" 4 14 6 +chart_text)
			(nn-view-words stage steer_name 4 (n2i (* h 0.55)) 6 +trace_lane)
			(nn-view-words stage pace_name 4 (n2i (* h 0.62)) 6 +trace_pace)
			(nn-view-words stage across_name 4 (n2i (* h 0.84)) 6 +trace_across)))
	(list stage width height speed brakes lane pace across zeros words :t
		(race-term terms :kmh +trace_least_kmh) (race-term terms :off +trace_least_across) (race-term terms :marks "braking")))

(defun traces-set (traces samples)
	; (traces-set traces samples)
	;the traces of the last minute of samples, each a +car_sample, the newest at the right
	(bind '(stage width height speed brakes lane pace across zeros words & least_kmh least_off marks) traces)
	(elem-set traces +car_traces_dirty :t)
	(defq w (n2q width) h (n2q height) x0 +trace_left x1 (- w +trace_right)
		;the strips, top and bottom of each
		s0 +trace_top s1 (* h 0.45) a0 (+ s1 +trace_gap) a1 (* h 0.72) c0 (+ a1 +trace_gap) c1 (- h +trace_gap)
		t_last (if (nempty? samples) (elem-get (last samples) +car_sample_ms) 0)
		most_kmh least_kmh most_across least_off
		ps (path) pl (path) pp (path) pa (path) bs (list))
	(each (lambda (sample)
			(enum-bind +car_sample sample kmh across)
			(setq most_kmh (max most_kmh kmh) most_across (max most_across (abs across))))
		samples)
	;the width the last minute, or all of it since the start till then
	(defq span (max +trace_least (min +trace_ms (- t_last (if (nempty? samples) (elem-get (first samples) +car_sample_ms) 0))))
		step (/ (- x1 x0) (n2q (/ span 250))))
	(each (lambda ((t kmh l p across braking))
			(defq x (- x1 (* (/ (n2q (- t_last t)) (n2q span)) (- x1 x0))))
			(when (>= x x0)
				(push ps x (- s1 (* (/ (n2q kmh) (n2q most_kmh)) (- s1 s0))))
				(push pl x (- a1 (* (/ (n2q (+ l 1000)) 2000.0) (- a1 a0))))
				(push pp x (- a1 (* (/ (n2q (+ p 1000)) 2000.0) (- a1 a0))))
				(push pa x (- c1 (* (/ (n2q (+ across most_across)) (n2q (* 2 most_across))) (- c1 c0))))
				(if (/= braking 0)
					(push bs (list :t (path x (- s1 3.0) (+ x step) (- s1 3.0) (+ x step) s1 x s1))))))
		samples)
	(each (lambda (fig p) (. fig :set_outline (if (> (length p) 2) (list (list :nil p)) (list))))
		(list speed lane pace across) (list ps pl pp pa))
	(. brakes :set_outline bs)
	(defq am (/ (+ a0 a1) 2.0) cm (/ (+ c0 c1) 2.0))
	(. zeros :set_outline (list (list :nil (path x0 am x1 am)) (list :nil (path x0 cm x1 cm))
		(list :nil (path x0 s1 x1 s1))))
	(chart-words (first words) (cat "speed, most " (str most_kmh) " km/h, " marks " red")))

(defun traces-draw (traces canvas dt)
	; (traces-draw traces canvas dt) -> :t | :nil
	(when (elem-get traces +car_traces_dirty)
		(elem-set traces +car_traces_dirty :nil)
		(stage-draw (elem-get traces +car_traces_stage) canvas dt :t)))
