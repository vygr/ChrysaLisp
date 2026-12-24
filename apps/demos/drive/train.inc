;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the drivers trained raced against each other with nothing drawn, race.inc,
; and scored, train.lisp
;
; A race: a circuit of a seed, a car a seat on the grid behind the start
; line, the first seat at the back, each driven by its brain, (race-nn),
; raced so many laps: each car's
; time back over the line so many times, its touches and its place. A
; driver tried is one seat of a field of the others, so its time is of
; racing them: two trials of the same seed are the same race but for it.
; A race may be recorded as it runs, all it says as a race said to those
; that watch, ./cast.inc, to be played back, and a circuit is named by two
; words of the dictionary, its seed the name's, so the app makes the same
; circuit of the name.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./circuit.inc")
(import "./race.inc")
(import "./cast.inc")
(import "lib/text/dictionary.inc")
(import "lib/math/random.inc")

;what a learner's car has not yet been told it earned, (learn-earned):
;where it was, its place and its touches as it was last told; its steps
;past the road's edge since, what its laps ended earned, and its steps
;held against the kerb's outside
(enums +owed 0
	(enum s place touch past laps off))

(defq
	;the seats of a race, the grid; how fast a car breathes; a step of the
	;race, seconds; what a touch costs, seconds
	+trial_cars 8 +trial_rate (n2d 0.3) +trial_dt (/ +double_1 (n2d 30)) +trial_touch +double_1/2
	;the circuits made, kept by seed, the most kept; the slowest a car may
	;average, m/s, past which its race is called off, its time the time it
	;would take at that
	+trial_kept 4 +trial_slowest (n2d 15)
	;a car stood still, slower than +trial_still m/s for +trial_still_time
	;seconds once the race is +trial_still_after old, is out of it, its
	;time as if called off there, so no race waits on one that has stopped;
	;long enough that one crawling round a hairpin is not, measured: 3 s
	;took good drivers out of a race they then went on to finish
	+trial_still +double_1 +trial_still_time +double_10 +trial_still_after +double_5
	;how far past the kerb a car out of a race is parked, metres
	+trial_parked +double_4
	;the words circuits are named of, the least and most letters of one
	+trial_words "lib/text/english.txt" +trial_least 4 +trial_most 8
	;a driver learning, (trial-learn): how many steps of the race each of
	;its acts is held, a tenth of a second; what it earns: the metres round
	;that earn 1, a place gained, less a touch, each act, and track limits:
	;an act with its car on the kerb, past the road's edge, all of
	;+learn_limits, a little, so the kerb is there to use, and one held
	;against the kerb's outside, run off, all of +learn_off, far more than
	;the metres it could gain then; its order across
	;the line at the end of each lap, first +learn_lap times the lap's
	;number, last none, so a place held counts all race and the later laps
	;most; and its place at the finish, first all of +learn_win, last none
	+learn_lap +double_1/2 +learn_hold +race_hold +learn_metres (n2d 100) +learn_place (str-to-double "0.5")
	+learn_touch (str-to-double "0.0") +learn_tick (str-to-double "0.005")
	+learn_limits (str-to-double "0.05") +learn_off +double_1 +learn_win +double_1
	;how much of a learner's try at its wheel and foot is kept from one act
	;to the next, so a try lasts a second or so, a brake tried a brake; and
	;its rate of learning at first, faster than the library's, measured:
	;slower never learnt to brake in 160 laps of a circuit, this did; and the
	;laps learnt by which it has halved, so it settles on what it has learnt,
	;measured: kept as it was, a driver that had learnt to brake drifted back
	;to flat out by 120 laps; halving by 60 it bettered the speed plan, and
	;its ten lap races halve it by 300, as a lap of one learnt as much
	+learn_keep (str-to-double "0.9") +learn_rate (str-to-double "0.001") +learn_decay (n2d 300))

(defun learn-rate (laps)
	; (learn-rate laps) -> rate
	;the rate a driver learns at, laps learnt already
	(/ +learn_rate (+ +double_1 (/ (n2d laps) +learn_decay))))

(defq *trial_circuits* (list) *trial_dict* :nil)

(defun trial-name (seed)
	; (trial-name seed) -> str
	;a circuit's name of a seed, two words of the dictionary: of plain
	;letters, neither too short nor too long, loaded the once
	(unless *trial_dict*
		(setq *trial_dict* (. (Dictionary 1009) :load_words (file-stream +trial_words) +trial_least +trial_most)))
	(join (map (# (. *trial_dict* :pick %0)) (rnd-picks seed 2)) " "))

(defun trial-circuit (seed)
	; (trial-circuit seed) -> circuit
	;the circuit of a seed, made once and kept
	(unless (defq c (some (lambda ((k c)) (if (= k seed) c)) *trial_circuits*))
		(setq c (circuit-make seed))
		(setq *trial_circuits* (cat (list (list seed c)) (slice *trial_circuits* 0 (min (dec +trial_kept) (length *trial_circuits*))))))
	c)

(defun trial-field (race n)
	; (trial-field race n) -> cars
	;n cars on the grid behind the start line, the first at the back, each
	;as quick as any, the race's cars
	(defq c (elem-get race +race_circuit) step (. c :find :step)
		start (- (* (n2d (. c :find :start)) step) +grid_front (* (n2d n) +grid_gap)))
	(race-field race (map! (lambda ()
			(defq k (!) side (if (= (logand k 1) 0) (race-grid-side race) (neg (race-grid-side race))))
			(car-make (+ start (* (n2d k) +grid_gap)) side (floats) +double_1 +trial_rate))
		'() 0 n)))

(defun trial-still (car time still)
	; (trial-still car time still) -> seconds
	;how long a car has stood still, still the seconds it had a step before:
	;on, a step more, if it is slower than +trial_still once the race is
	;+trial_still_after old, else none
	(if (and (> time +trial_still_after) (< (elem-get car +car_v) +trial_still)) (+ still +trial_dt) +double_0))

(defun trial-out (race car)
	; (trial-out race car) -> car
	;a car out of the race parked off the road beside where it stopped, as a
	;car retired is, +trial_parked past the kerb on its side, in no one's
	;way, and driven no more
	(defq side (if (< (elem-get car +car_across) +double_0) +double_-1 +double_1))
	(elem-set car +car_across (* side (+ (race-edge race) +kerb_wide +trial_parked)))
	(elem-set car +car_v +double_0)
	car)

(defun trial-race (seed brains laps &optional until record)
	; (trial-race seed brains laps [until record]) -> ((time touches place) ...)
	;a race on the circuit of a seed, so many laps, a car a brain, the first
	;at the back of the grid: each car's time back over the
	;line so many times, or as at +trial_slowest from where it is if it is
	;not by then, or stood still, (trial-still), its touches and its place.
	;Run till every car is home or out, or till the car of seat until is,
	;when only its time is wanted. record,
	;(name names argbs recorder), the race recorded as it runs, the circuit
	;of the name, each car's name and colour, to the recorder, (cast-recorder)
	(defq c (trial-circuit seed) race (race-make c) cars (trial-field race (length brains))
		finish (+ (* (n2d (. c :find :start)) (. c :find :step)) (* (n2d laps) (. c :find :length)))
		most (/ (- finish (elem-get (first cars) +car_s)) +trial_slowest) time +double_0
		homes (fill (list) (length cars) :nil) stills (fill (list) (length cars) +double_0)
		outs (fill (list) (length cars) :nil) cast :nil)
	(when record
		(bind '(name names argbs recorder) record)
		(setq cast (cast-start recorder name laps race names argbs)))
	(while (and (< time most) (if until (not (elem-get homes until)) (some (# (not %0)) homes)))
		(task-slice)
		(each (lambda (car brain out)
				(unless out
					(defq xy (race-nn brain race car))
					(if cast (cast-asked cast (!) xy))
					(bind '(x y) xy)
					(race-steer race car x y +trial_dt)))
			cars brains outs)
		(setq time (+ time +trial_dt))
		(each (lambda (car home still)
				(unless home
					(elem-set stills (!) (defq st (trial-still car time still)))
					(cond
						((>= (elem-get car +car_s) finish) (elem-set homes (!) time))
						((>= st +trial_still_time)
							(elem-set homes (!) (+ time (/ (- finish (elem-get car +car_s)) +trial_slowest)))
							(elem-set outs (!) :t)
							(trial-out race car)))))
			cars homes stills)
		(when cast
			(cast-laps cast cars time)
			(cast-frame cast race time)))
	(if cast (cast-end cast cars))
	(defq times (map (lambda (car home)
			(ifn home (+ time (/ (- finish (elem-get car +car_s)) +trial_slowest)) home))
		cars homes))
	(map (lambda (car t)
			(list t (elem-get car +car_touch) (inc (reduce (# (if (< %1 t) (inc %0) %0)) times 0))))
		cars times))

(defun trial-place (cars car)
	; (trial-place cars car) -> place
	;a car's place, 1 and one more for each car further round
	(defq s (elem-get car +car_s))
	(inc (reduce (# (if (> (elem-get %1 +car_s) s) (inc %0) %0)) cars 0)))

(defun learn-earned (cars me was)
	; (learn-earned cars me was) -> double
	;what a learner's car earned since was, (s place touches past), which
	;is moved on to now: the metres it went over +learn_metres,
	;+learn_place each place gained, less +learn_touch a touch, +learn_tick,
	;+learn_limits of the share of its steps past the road's edge and
	;+learn_off of those held against the kerb's outside, and what its laps
	;ended since earned, (learn-lap)
	(enum-bind +owed was s place touch past laps off)
	(defq was_s s was_place place was_touch touch)
	(defq s (elem-get me +car_s) place (trial-place cars me) touch (elem-get me +car_touch))
	(elem-set was +owed_s s)
	(elem-set was +owed_place place)
	(elem-set was +owed_touch touch)
	(elem-set was +owed_past 0)
	(elem-set was +owed_laps +double_0)
	(elem-set was +owed_off 0)
	(- (+ (/ (- s was_s) +learn_metres) (* +learn_place (n2d (- was_place place))) laps)
		(* +learn_touch (n2d (- touch was_touch))) +learn_tick
		(/ (+ (* +learn_limits (n2d past)) (* +learn_off (n2d off))) (n2d +learn_hold))))

(defun learn-lap (cars me was lap)
	; (learn-lap cars me was lap)
	;a learner's car across the line at the end of lap: +learn_lap times
	;lap, all of it first across, none last, owed with what it earns next
	(elem-set was +owed_laps (+ (elem-get was +owed_laps) (/ (* +learn_lap (n2d lap) (n2d (- (length cars) (trial-place cars me))))
		(n2d (max 1 (dec (length cars))))))))

(defun trial-learn (seed brains laps at agent)
	; (trial-learn seed brains laps at agent) -> (time touches place)
	;a race as (trial-race) runs it, the car of seat at driven by an agent
	;learning, lib/nn/rl.inc, the others by their brains: an act drawn each
	;+learn_hold steps, (rl-act), and told what it earned, (rl-keep), the
	;metres it went, places it gained, less its touches, the act's own cost
	;and its steps past the road's edge, its order across the line each lap,
	;(learn-lap); at its finish its place,
	;(trial-place), the run of its acts ended for good, (rl-end); stood
	;still, (trial-still), ended for good there, all it might have earned
	;after lost; or ended at its value if the race is called off first. An
	;other car stood still is out, parked, (trial-out). Run till its car is
	;home or out; its time, touches and place, the time of one not home as
	;(trial-race) has it
	(defq c (trial-circuit seed) race (race-make c) cars (trial-field race (length brains))
		finish (+ (* (n2d (. c :find :start)) (. c :find :step)) (* (n2d laps) (. c :find :length)))
		most (/ (- finish (elem-get (first cars) +car_s)) +trial_slowest) time +double_0
		me (elem-get cars at) home :nil ticks 0 acted :nil obs :nil xy (list +double_0 +double_0)
		edge (race-edge race) stills (fill (list) (length cars) +double_0) outs (fill (list) (length cars) :nil))
	(defq was (list (elem-get me +car_s) (trial-place cars me) 0 0 +double_0 0)
		lap_length (. c :find :length) lap 1 line (+ (* (n2d (. c :find :start)) (. c :find :step)) lap_length))
	(while (and (< time most) (not home) (not (elem-get outs at)))
		(task-slice)
		(when (= ticks 0)
			(if acted (rl-keep agent obs acted (learn-earned cars me was)))
			(setq obs (car-sight race me) acted (rl-act agent obs) xy (race-xy (first acted))))
		(each (lambda (car brain out)
				(unless out
					(bind '(x y) (if (eql car me) xy (race-nn brain race car)))
					(race-steer race car x y +trial_dt)))
			cars brains outs)
		(each (lambda (car still out)
				(unless out
					(elem-set stills (!) (defq st (trial-still car (+ time +trial_dt) still)))
					(when (>= st +trial_still_time)
						(elem-set outs (!) :t)
						(unless (eql car me) (trial-out race car)))))
			cars stills outs)
		(if (> (abs (elem-get me +car_across)) edge) (elem-set was +owed_past (inc (elem-get was +owed_past))))
		(if (>= (abs (elem-get me +car_across)) (+ edge +kerb_wide)) (elem-set was +owed_off (inc (elem-get was +owed_off))))
		(when (>= (elem-get me +car_s) line)
			(learn-lap cars me was lap)
			(setq lap (inc lap) line (+ line lap_length)))
		(setq time (+ time +trial_dt) ticks (% (inc ticks) +learn_hold)
			home (>= (elem-get me +car_s) finish)))
	(defq place (trial-place cars me))
	(cond
		(home
			(rl-keep agent obs acted (+ (learn-earned cars me was)
				(/ (* +learn_win (n2d (- (length cars) place))) (n2d (max 1 (dec (length cars)))))))
			(rl-end agent +double_0))
		((elem-get outs at)
			(rl-keep agent obs acted (learn-earned cars me was))
			(rl-end agent +double_0))
		(:t (rl-keep agent obs acted (learn-earned cars me was))
			(rl-end agent (third (rl-act agent (car-sight race me))))))
	(list (if home time (+ time (/ (- finish (elem-get me +car_s)) +trial_slowest)))
		(elem-get me +car_touch) place))

(defun trial-score (result)
	; (trial-score result) -> double
	;a car's score of its (time touches place), its time and +trial_touch a
	;touch, less, the higher the better
	(bind '(t touches &ignore) result)
	(neg (+ t (* (n2d touches) +trial_touch))))
