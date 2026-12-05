;a child of train.lisp: the drivers being trained raced against each other
;as they are watched, in time, on named circuits one after another, and
;all of it said to those that watch the run, lib/task/watch.inc, as a voice of
;it: each race's circuit as it begins, every car's place, lap, gaps, laps
;and where it is every quarter second, and the finish.
;
;It is sent a mailbox, and sends back its voice's for the run to give it
;those that watch, (watch-relay); then (:field ((id description kind
;params argb) ...)), the drivers best first, each its colour, raced from the next race on, the
;best at the back of the grid, a car each, the rule's in any seat left; and
;"" to go. It goes too when the run is no longer there to watch.
(import "lib/task/watch.inc")
(import "lib/text/dictionary.inc")
(import "lib/math/random.inc")
(import "./train.inc")
(import "./plan.inc")

(defq
	;the circuits raced, each named by two words of the dictionary picked by
	;a seed, as the app makes a circuit of a name, so any race can be driven
	;in it by its name: the words, the least and most letters of one; how
	;many laps, how often the cars are said, s, how long the result stands,
	;and every how many seconds the run is looked for
	+live_words "lib/text/english.txt" +live_least 4 +live_most 8 +live_a (code "a") +live_z (code "z")
	+live_laps 3 +live_every +double_1/4 +live_rest 10 +live_look 10
	;the names of the rule's cars by their colours, a seat a car
	+live_rule ''("Black" "Red" "Blue" "Orange" "Teal" "Silver" "Yellow" "Green")
	+live_turn (/ (n2d 1000) +double_2pi) +live_dm +double_10 +live_kmh (n2d 3.6)
	+live_least_v (n2d 5) +live_milli (n2d 1000) +live_micro (n2d 1000000) +live_spare (n2d 60)
	;how long the drivers are waited for before the first race, microseconds
	+live_first 10000000
	;the drivers of the next race, ((id brain) ...), whether to go on, and
	;the run watched; the words circuits are named of
	*live_field* (list) *live_on* :t *live_run* :nil *live_dict* :nil)

(defun live-hear ()
	; (live-hear)
	;what the run has sent, if anything: the drivers, or to go
	(while (mail-poll (list (task-mbox)))
		(defq msg (mail-read (task-mbox)))
		(cond
			((eql msg "") (setq *live_on* :nil))
			((eql (first (defq thing (watch-heard msg))) :field)
				(setq *live_field* (map (lambda ((id description kind params argb))
						(list id (race-brain (nn-model description kind) params) argb))
					(second thing)))))))

(defun live-name (seed)
	; (live-name seed) -> str
	;a circuit's name of a seed, two words of the dictionary: of plain
	;letters, neither too short nor too long, loaded the once
	(unless *live_dict*
		(setq *live_dict* (Dictionary 1009))
		(lines! (lambda (line)
				(task-slice)
				(each (lambda (word)
						(and (<= +live_least (length word) +live_most) (every (# (<= +live_a (code %0) +live_z)) word)
							(. *live_dict* :insert_word word)))
					(split line " "))
				;on to the next line, (lines!) stops at the first that gives more
				:nil)
			(file-stream +live_words)))
	(defq words (. *live_dict* :words))
	(join (map (# (elem-get words (n2i (floor (* %0 (n2d (length words))))))) (rnd-picks seed 2)) " "))

(defun live-there? ()
	; (live-there?) -> :t | :nil
	;the run still there to be watched
	(some (lambda ((& mbox)) (eql mbox *live_run*)) (watch-runs)))

(defun live-wait (voice secs)
	; (live-wait voice secs)
	;so many seconds, those that come to watch told all, the run heard
	(defq until (+ (pii-time) (* secs 1000000)))
	(while (and *live_on* (< (pii-time) until))
		(watch-poll voice)
		(live-hear)
		(task-sleep 100000)))

(defun live-race (voice name)
	; (live-race voice name)
	;a race on the circuit of a name, +live_laps, in time, said as it goes
	(defq seed (circuit-seed name) c (trial-circuit seed) race (race-make c) cars (trial-field race seed)
		field *live_field* n (length cars)
		;each seat's brain and name, the drivers' first, the rule's after
		brains (map (lambda (&ignore) (if (< (!) (length field)) (second (elem-get field (!))))) cars)
		names (map (lambda (rule_name) (if (< (!) (length field)) (cat "#" (str (first (elem-get field (!))))) rule_name))
			+live_rule)
		lap_len (. c :find :length) line_s (* (n2d (. c :find :start)) (. c :find :step))
		plan (circuit-plan c) lo_x (first (elem-get plan 4)) lo_z (second (elem-get plan 4))
		laps_done (map (lambda (&ignore) -1) cars) lap_start (map (lambda (&ignore) +double_0) cars)
		asked (map (lambda (&ignore) (list +double_0 +double_0)) cars)
		lap_last (map (lambda (&ignore) 0) cars) lap_best (map (lambda (&ignore) 0) cars) finish (map (lambda (&ignore) :nil) cars)
		clock_most (+ (/ (* (n2d +live_laps) lap_len) +trial_slowest) +live_spare)
		clock +double_0 say_at +double_0 look_at (n2d +live_look) t0 (pii-time))
	(watch-say voice (list :race_start name +live_laps (n2i lap_len) (slice plan 0 4)
		(map (lambda (car_name argb) (list car_name (if (< (!) (length field)) (third (elem-get field (!))) argb)))
			names +livery_argbs)))
	;a driver's car as quick as any
	(each (lambda (car brain) (if brain (elem-set car +car_skill +double_1))) cars brains)
	(while (and *live_on* (< clock clock_most) (some (# (not %0)) finish))
		;as far as the clock, but never more than a second behind it
		(defq clock_due (/ (n2d (- (pii-time) t0)) +live_micro))
		(when (> (- clock_due clock) +double_1)
			(setq t0 (- (pii-time) (n2i (* clock +live_micro))) clock_due clock))
		(while (< clock clock_due)
			;each car driven a step, what its driver asked of it kept
			(task-slice)
			(each (lambda (car brain)
					(defq xy (if brain (race-nn brain race car) (race-rule race car)))
					(elem-set asked (!) xy)
					(bind '(x y) xy)
					(race-drive race car x y +trial_dt))
				cars brains)
			(setq clock (+ clock +trial_dt))
			;each car over the line: its lap timed, its finish
			(each (lambda (car)
					(defq i (!) k (n2i (floor (/ (- (elem-get car +car_s) line_s) lap_len))))
					(when (> k (elem-get laps_done i))
						(when (>= k 1)
							(defq lap (n2i (* (- clock (elem-get lap_start i)) +live_milli)))
							(elem-set lap_last i lap)
							(elem-set lap_best i (if (= (elem-get lap_best i) 0) lap (min lap (elem-get lap_best i)))))
						(elem-set lap_start i clock)
						(elem-set laps_done i k)
						(and (>= k +live_laps) (not (elem-get finish i)) (elem-set finish i clock))))
				cars))
		(when (>= clock say_at)
			(setq say_at (+ say_at +live_every))
			(watch-say voice (list :race (n2i (* clock +live_milli)) (live-cars race cars laps_done finish lap_last lap_best
				asked lo_x lo_z lap_len line_s))))
		(when (>= clock look_at)
			(setq look_at (+ look_at (n2d +live_look)))
			(unless (live-there?) (setq *live_on* :nil)))
		(watch-poll voice)
		(live-hear)
		(task-sleep 20000))
	(defq order (live-order cars finish))
	(watch-say voice (list :race_end (map (lambda (i)
			(defq f (elem-get finish i))
			(list (inc (!)) (elem-get names i) (if f (n2i (* f +live_milli)) 0) (elem-get lap_best i)
				(elem-get (elem-get cars i) +car_touch)))
		order)))
	(live-wait voice +live_rest))

(defun live-order (cars finish)
	; (live-order cars finish) -> (i ...)
	;the cars by their places: those home by their times, then the rest by
	;how far lap_part they are
	(sort (map (lambda (&ignore) (!)) cars) (lambda (a b)
		(defq fa (elem-get finish a) fb (elem-get finish b))
		(cond
			((and fa fb) (if (< fa fb) -1 1))
			(fa -1)
			(fb 1)
			((> (elem-get (elem-get cars a) +car_s) (elem-get (elem-get cars b) +car_s)) -1)
			(:t 1)))))

(defun live-cars (race cars laps_done finish lap_last lap_best asked lo_x lo_z lap_len line_s)
	; (live-cars race cars laps_done finish lap_last lap_best asked lo_x lo_z lap_len line_s) -> cars said
	;each car as :race says it, in the order of the field
	(defq order (live-order cars finish) places (map (lambda (&ignore) 0) cars) lead (elem-get cars (first order))
		lead_s (elem-get lead +car_s) lead_f (elem-get finish (first order)))
	(each (lambda (i) (elem-set places i (inc (!)))) order)
	(map (lambda (car)
			(defq i (!) s (elem-get car +car_s) v (elem-get car +car_v) f (elem-get finish i)
				at (race-at race s (elem-get car +car_across))
				lap_part (- (/ (- s line_s) lap_len) (floor (/ (- s line_s) lap_len)))
				gap (cond
					((= (elem-get places i) 1) 0)
					((and f lead_f) (n2i (* (- f lead_f) +live_milli)))
					((n2i (* (/ (- lead_s s) (max v +live_least_v)) +live_milli)))))
			(list (elem-get places i) (min +live_laps (max 1 (inc (elem-get laps_done i)))) (n2i (* lap_part +live_milli))
				(n2i (* (- (first at) lo_x) +live_dm)) (n2i (* (- (third at) lo_z) +live_dm))
				(n2i (* (elem-get car +car_angle) +live_turn)) (n2i (* v +live_kmh)) gap
				(elem-get lap_last i) (elem-get lap_best i) (elem-get car +car_touch)
				(n2i (* (elem-get car +car_across) +live_dm))
				(n2i (* (first (elem-get asked i)) +live_milli)) (n2i (* (second (elem-get asked i)) +live_milli))
				(if (elem-get car +car_braking) 1 0) (n2i (elem-get car +car_gone))
				;where round the circuit from its start, decimetres, to place it there
				(n2i (* (- s (* lap_len (floor (/ s lap_len)))) +live_dm))))
		cars))

(defun main ()
	(defq reply (mail-read (task-mbox)) voice (watch-voice))
	(mail-send reply (elem-get voice 1))
	;the run's mailbox as the plain string (watch-runs) gives, not a net id
	(setq *live_run* (cat "" (mail-read (task-mbox))))
	;the drivers, sent at once, waited for a little before the first race,
	;so it is theirs and not the rule's
	(defq until (+ (pii-time) +live_first))
	(while (and (empty? *live_field*) *live_on* (< (pii-time) until))
		(live-hear)
		(task-sleep 50000))
	;a seed of its own each run, so each run races circuits of its own
	(defq k (random 1000000))
	(while *live_on*
		(live-race voice (live-name k))
		(setq k (inc k))))
