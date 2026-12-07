;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the drivers trained raced against each other with nothing drawn, race.inc,
; and scored, train.lisp
;
; A race: a circuit of a seed, a car a seat on the grid behind the start
; line, the first seat at the back, each driven by its brain, (race-nn), or
; the rule's if it has none, (race-rule), raced so many laps: each car's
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

(defq
	;the seats of a race, the grid; how fast a car breathes; a step of the
	;race, seconds; what a touch costs, seconds
	+trial_cars 8 +trial_rate (n2d 0.3) +trial_dt (/ +double_1 (n2d 30)) +trial_touch +double_1/2
	;the circuits made, kept by seed, the most kept; the slowest a car may
	;average, m/s, past which its race is called off, its time the time it
	;would take at that
	+trial_kept 4 +trial_slowest (n2d 15)
	;the words circuits are named of, the least and most letters of one
	+trial_words "lib/text/english.txt" +trial_least 4 +trial_most 8 +trial_a (code "a") +trial_z (code "z"))

(defq *trial_circuits* (list) *trial_dict* :nil)

(defun trial-name (seed)
	; (trial-name seed) -> str
	;a circuit's name of a seed, two words of the dictionary: of plain
	;letters, neither too short nor too long, loaded the once
	(unless *trial_dict*
		(setq *trial_dict* (Dictionary 1009))
		(lines! (lambda (line)
				(task-slice)
				(each (lambda (word)
						(and (<= +trial_least (length word) +trial_most) (every (# (<= +trial_a (code %0) +trial_z)) word)
							(. *trial_dict* :insert_word word)))
					(split line " "))
				;on to the next line, (lines!) stops at the first that gives more
				:nil)
			(file-stream +trial_words)))
	(defq words (. *trial_dict* :words))
	(join (map (# (elem-get words (n2i (floor (* %0 (n2d (length words))))))) (rnd-picks seed 2)) " "))

(defun trial-circuit (seed)
	; (trial-circuit seed) -> circuit
	;the circuit of a seed with its line, made once and kept
	(unless (defq c (some (lambda ((k c)) (if (= k seed) c)) *trial_circuits*))
		(setq c (circuit-make seed))
		(line-of c)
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
			(car-make (+ start (* (n2d k) +grid_gap)) +double_1 side (floats) +double_1 +trial_rate +double_1))
		'() 0 n)))

(defun trial-race (seed brains laps &optional until record)
	; (trial-race seed brains laps [until record]) -> ((time touches place) ...)
	;a race on the circuit of a seed, so many laps, a car a brain, the first
	;at the back of the grid, :nil the rule's: each car's time back over the
	;line so many times, or as at +trial_slowest from where it is if it is
	;not by then, its touches and its place. Run till every car is home, or
	;till the car of seat until is, when only its time is wanted. record,
	;(name names argbs recorder), the race recorded as it runs, the circuit
	;of the name, each car's name and colour, to the recorder, (cast-recorder)
	(defq c (trial-circuit seed) race (race-make c) cars (trial-field race (length brains))
		finish (+ (* (n2d (. c :find :start)) (. c :find :step)) (* (n2d laps) (. c :find :length)))
		most (/ (- finish (elem-get (first cars) +car_s)) +trial_slowest) time +double_0
		homes (fill (list) (length cars) :nil) cast :nil)
	(when record
		(bind '(name names argbs recorder) record)
		(setq cast (cast-start recorder name laps race names argbs)))
	(while (and (< time most) (if until (not (elem-get homes until)) (some (# (not %0)) homes)))
		(task-slice)
		(each (lambda (car brain)
				(defq xy (if brain (race-nn brain race car) (race-rule race car)))
				(if cast (cast-asked cast (!) xy))
				(bind '(x y) xy)
				(race-drive race car x y +trial_dt))
			cars brains)
		(setq time (+ time +trial_dt))
		(each (lambda (car home)
				(and (not home) (>= (elem-get car +car_s) finish) (elem-set homes (!) time)))
			cars homes)
		(when cast
			(cast-laps cast cars time)
			(cast-frame cast race time)))
	(if cast (cast-end cast cars))
	(defq times (map (lambda (car home)
			(ifn home (+ time (/ (- finish (elem-get car +car_s)) +trial_slowest)) home))
		cars homes))
	(map (lambda (car t)
			(list t (elem-get car +car_touch) (inc (reduce (lambda (n u) (if (< u t) (inc n) n)) times 0))))
		cars times))

(defun trial-score (result)
	; (trial-score result) -> double
	;a car's score of its (time touches place), its time and +trial_touch a
	;touch, less, the higher the better
	(bind '(t touches &ignore) result)
	(neg (+ t (* (n2d touches) +trial_touch))))
