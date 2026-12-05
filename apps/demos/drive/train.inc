;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a network's brain tried in a race run with nothing drawn, race.inc, and
; scored, for a driver to be trained on, train.lisp
;
; A trial: a circuit of a seed, its field on the grid behind the start
; line, the one car at the back driven by the network tried, (race-nn),
; every other by what it is tried against, the rule at quicknesses of the
; seed, (race-rule), raced so many laps, till that one car is back over the
; line so many times; its time, and so much more for each time it touched
; another, the less the better. One car tried at a time, so its time is
; its own: two trials of the same seed are the same race but for it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./circuit.inc")
(import "./race.inc")

(defq
	;the field: how many cars; the grid, how far in front of the start its
	;front slot is and how far apart its slots are; the rule cars'
	;quickness, the least and the most, and how fast they breathe; a step of
	;the race, seconds; what a touch costs, metres
	+trial_cars 8 +trial_front (n2d 6.5) +trial_gap (n2d 5.5)
	+trial_skill_least (n2d 0.95) +trial_skill_most (n2d 0.99) +trial_rate (n2d 0.3)
	+trial_dt (/ +double_1 (n2d 30)) +trial_touch +double_1/2
	;the slowest a car may average, m/s, past which its race is called off,
	;its time the time it would take at that
	;the circuits made, kept by seed, the most kept
	+trial_kept 4 +trial_slowest (n2d 15)
	;the colours of the cars as the app paints them, black, the user's, then
	;its liveries, a driver's colour wherever it is shown
	+trial_argbs ''(0xff101010 0xffb81010 0xff1030a0 0xffff6a05 0xff008478 0xffbdbfc6 0xfff2c705 0xff00471f))

(defq *trial_circuits* (list))

(defun trial-circuit (seed)
	; (trial-circuit seed) -> circuit
	;the circuit of a seed with its line, made once and kept
	(unless (defq c (some (lambda ((k c)) (if (= k seed) c)) *trial_circuits*))
		(setq c (circuit-make seed))
		(line-of c)
		(setq *trial_circuits* (cat (list (list seed c)) (slice *trial_circuits* 0 (min (dec +trial_kept) (length *trial_circuits*))))))
	c)

(defun trial-field (race seed)
	; (trial-field race seed) -> cars
	;the field on the grid behind the start line, the slot at the back the
	;one tried, the rule's quicknesses of the seed, the race's cars
	(defq c (elem-get race +race_circuit) step (. c :find :step) picks (rnd-picks seed +trial_cars)
		start (- (* (n2d (. c :find :start)) step) +trial_front (* (n2d +trial_cars) +trial_gap))
		cars (map! (lambda ()
				(defq k (!) side (if (= (logand k 1) 0) +grid_side (neg +grid_side)))
				(car-make (+ start (* (n2d k) +trial_gap))
					(+ +trial_skill_least (* (- +trial_skill_most +trial_skill_least) (elem-get picks k)))
					side (floats) +double_1 +trial_rate +double_1))
			'() 0 +trial_cars))
	(elem-set (first cars) +car_skill +double_1)
	(race-field race cars))

(defun trial-step (race brain mine)
	; (trial-step race brain mine)
	;each car of a race driven a step, the one tried by its brain, :nil the
	;rule's as the rest; the node's other tasks let in, its mail, a desktop
	(task-slice)
	(each (lambda (car)
			(bind '(x y) (if (and brain (eql car mine)) (race-nn brain race car) (race-rule race car)))
			(race-drive race car x y +trial_dt))
		(elem-get race +race_cars)))

(defun trial-race (seed brain laps)
	; (trial-race seed brain laps) -> (score time touches place)
	;a race on the circuit of a seed, so many laps, the network's car from
	;the back, (trial-field): its time back over the line so many times, or
	;at +trial_slowest if it is not by then, its touches and its place,
	;and its score, its time and +trial_touch a touch, less, the higher the
	;better. brain :nil, that car too the rule's, what a network is
	;measured by
	(defq c (trial-circuit seed) race (race-make c) cars (trial-field race seed) mine (first cars)
		line (* (n2d (. c :find :start)) (. c :find :step)) finish (+ line (* (n2d laps) (. c :find :length)))
		most (/ (- finish (elem-get mine +car_s)) +trial_slowest) time +double_0)
	(while (and (< (elem-get mine +car_s) finish) (< time most))
		(trial-step race brain mine)
		(setq time (+ time +trial_dt)))
	(defq s (elem-get mine +car_s) touches (elem-get mine +car_touch)
		place (inc (reduce (lambda (n o) (if (> (elem-get o +car_s) s) (inc n) n)) cars 0)))
	(if (< s finish) (setq time (+ time (/ (- finish s) +trial_slowest))))
	(list (neg (+ time (* (n2d touches) +trial_touch))) time touches place))
