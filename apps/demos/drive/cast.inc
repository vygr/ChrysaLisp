;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a race said as it is run, to any that watch it, lib/task/watch.inc: its
; start, a frame of every car a quarter second apart, and its finish, as
; the top of lib/task/watch.inc says them. The trained drivers' race,
; train_live.lisp, and the app's own race, app.lisp, say theirs by it.
;
; A cast keeps what the race does not: each car's laps, when it crossed the
; line last, its last and best lap, when it finished, and what its driver
; asked of it last. A race of no laps, 0, has no finish and goes on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")
(import "./plan.inc")

(enums +cast 0
	(enum voice names laps lap_len line lo_x lo_z laps_done lap_start lap_last lap_best finish asked say_at))

(defq
	;how often the cars are said, s; ms in a second, decimetres in a metre,
	;a turn in 1000ths, km/h in m/s; the least speed a gap is of
	+cast_every +double_1/4 +cast_milli (n2d 1000) +cast_dm +double_10
	+cast_turn (/ (n2d 1000) +double_2pi) +cast_kmh (n2d 3.6) +cast_least_v (n2d 5))

(defun cast-start (voice name laps race names argbs &optional look)
	; (cast-start voice name laps race names argbs [look]) -> cast
	;a race begun, said: its circuit's name, its laps, 0 none, its plan,
	;(circuit-plan), each car's name and colour, in the order of its cars,
	;and the car to look at first, the player's of a game
	(defq c (elem-get race +race_circuit) cars (elem-get race +race_cars) plan (circuit-plan c)
		lap_len (. c :find :length) none (map (lambda (&ignore) 0) cars))
	(watch-say voice (cat (list :race_start name laps (n2i lap_len) (slice plan 0 4)
		(map (lambda (car_name argb) (list car_name argb)) names argbs)) (if look (list look) '())))
	(list voice names laps lap_len (* (n2d (. c :find :start)) (. c :find :step))
		(first (elem-get plan 4)) (second (elem-get plan 4))
		(map (lambda (&ignore) -1) cars) (map (lambda (&ignore) +double_0) cars) (cat none) (cat none)
		(map (lambda (&ignore) :nil) cars) (map (lambda (&ignore) (list +double_0 +double_0)) cars) +double_0))

(defun cast-asked (cast i xy)
	; (cast-asked cast i xy)
	;what the driver of car i asked of it, its x and y
	(elem-set (elem-get cast +cast_asked) i xy))

(defun cast-laps (cast cars clock)
	; (cast-laps cast cars clock)
	;each car over the line since: its lap timed, and its finish, a race of
	;laps
	(bind '(& & laps lap_len line & & laps_done lap_start lap_last lap_best finish &ignore) cast)
	(each (lambda (car)
			(defq i (!) k (n2i (floor (/ (- (elem-get car +car_s) line) lap_len))))
			(when (> k (elem-get laps_done i))
				(when (>= k 1)
					(defq lap (n2i (* (- clock (elem-get lap_start i)) +cast_milli)))
					(elem-set lap_last i lap)
					(elem-set lap_best i (if (= (elem-get lap_best i) 0) lap (min lap (elem-get lap_best i)))))
				(elem-set lap_start i clock)
				(elem-set laps_done i k)
				(and (> laps 0) (>= k laps) (not (elem-get finish i)) (elem-set finish i clock))))
		cars))

(defun cast-order (cast cars)
	; (cast-order cast cars) -> (i ...)
	;the cars by their places: those home by their times, then the rest by
	;how far round they are
	(defq finish (elem-get cast +cast_finish))
	(sort (map (lambda (&ignore) (!)) cars) (lambda (a b)
		(defq fa (elem-get finish a) fb (elem-get finish b))
		(cond
			((and fa fb) (if (< fa fb) -1 1))
			(fa -1)
			(fb 1)
			((> (elem-get (elem-get cars a) +car_s) (elem-get (elem-get cars b) +car_s)) -1)
			(:t 1)))))

(defun cast-frame (cast race clock)
	; (cast-frame cast race clock)
	;each car said, as :race says it, if a quarter second has gone since
	;the last; and those come to watch told all
	(defq cars (elem-get race +race_cars))
	(when (>= clock (elem-get cast +cast_say_at))
		(elem-set cast +cast_say_at (+ clock +cast_every))
		(bind '(voice & laps lap_len line lo_x lo_z laps_done & lap_last lap_best finish asked &ignore) cast)
		(defq order (cast-order cast cars) places (map (lambda (&ignore) 0) cars) lead (elem-get cars (first order))
			lead_s (elem-get lead +car_s) lead_f (elem-get finish (first order)))
		(each (lambda (i) (elem-set places i (inc (!)))) order)
		(watch-say voice (list :race (n2i (* clock +cast_milli)) (map (lambda (car)
				(defq i (!) s (elem-get car +car_s) v (elem-get car +car_v) f (elem-get finish i)
					at (race-at race s (elem-get car +car_across))
					lap_part (- (/ (- s line) lap_len) (floor (/ (- s line) lap_len)))
					gap (cond
						((= (elem-get places i) 1) 0)
						((and f lead_f) (n2i (* (- f lead_f) +cast_milli)))
						((n2i (* (/ (- lead_s s) (max v +cast_least_v)) +cast_milli)))))
				(list (elem-get places i) (max 1 (if (> laps 0) (min laps (inc (elem-get laps_done i))) (inc (elem-get laps_done i))))
					(n2i (* lap_part +cast_milli))
					(n2i (* (- (first at) lo_x) +cast_dm)) (n2i (* (- (third at) lo_z) +cast_dm))
					(n2i (* (elem-get car +car_angle) +cast_turn)) (n2i (* v +cast_kmh)) gap
					(elem-get lap_last i) (elem-get lap_best i) (elem-get car +car_touch)
					(n2i (* (elem-get car +car_across) +cast_dm))
					(n2i (* (first (elem-get asked i)) +cast_milli)) (n2i (* (second (elem-get asked i)) +cast_milli))
					(if (elem-get car +car_braking) 1 0) (n2i (elem-get car +car_gone))
					;where round the circuit from its start, decimetres, to place it there
					(n2i (* (- s (* lap_len (floor (/ s lap_len)))) +cast_dm))))
			cars))))
	(watch-poll (elem-get cast +cast_voice)))

(defun cast-end (cast cars)
	; (cast-end cast cars)
	;the result said: each car by its place, its time home, 0 not home, its
	;best lap and its touches
	(bind '(voice names & & & & & & & & lap_best finish &ignore) cast)
	(watch-say voice (list :race_end (map (lambda (i)
			(defq f (elem-get finish i))
			(list (inc (!)) (elem-get names i) (if f (n2i (* f +cast_milli)) 0) (elem-get lap_best i)
				(elem-get (elem-get cars i) +car_touch)))
		(cast-order cast cars)))))

(defun cast-home? (cast)
	; (cast-home? cast) -> :t | :nil
	;every car home, a race of laps
	(every (# %0) (elem-get cast +cast_finish)))
