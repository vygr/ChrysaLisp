;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a race said as it is run, to any that watch it, lib/task/watch.inc: its
; start, a frame of every car a quarter second apart, and its finish, as
; the top of lib/task/watch.inc says them, to those that watch, or to a
; recorder, (cast-recorder), to be played back later: the training's
; races, train.inc, are recorded so, and Drive's live mode plays the one
; kept.
;
; A cast keeps what the race does not: each car's laps, when it crossed the
; line last, its last and best lap, when it finished, and what its driver
; asked of it last. A race of no laps, 0, has no finish and goes on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")
(import "./plan.inc")
(import "lib/nav/race_records.inc")

(enums +cast 0
	(enum voice names laps lap_len line lo_x lo_z laps_done lap_start lap_last lap_best finish asked say_at
		sectors_done sector_start lead_at))

(defq
	;how often the cars are said, s; ms in a second, decimetres in a metre,
	;a turn in 1000ths, km/h in m/s; the least speed a gap is of
	+cast_every +double_1/4 +cast_milli (n2d 1000) +cast_dm +double_10
	+cast_turn (/ (n2d 1000) +double_2pi) +cast_kmh (n2d 3.6) +cast_least_v (n2d 5))

(defun cast-recorder (out)
	; (cast-recorder out) -> recorder
	;a voice that writes what is said to a stream, in order, not to any
	;that watch: each thing its length and its text, (watch-text), read
	;back by (cast-heard)
	(list :record out))

(defun cast-heard (in)
	; (cast-heard in) -> :nil | thing
	;the next thing a recorder wrote, :nil at the stream's end
	(if (defq n (read-int in)) (watch-heard (read-blk in n))))

(defun cast-say (voice thing)
	; (cast-say voice thing)
	;a thing said to those that watch, or written by a recorder
	(cond
		((eql (first voice) :record)
			(defq text (watch-text thing) out (second voice))
			(write-int out (length text))
			(write-blk out text))
		((watch-say voice thing))))

(defun cast-start (voice name laps race names argbs &optional look race_code)
	; (cast-start voice name laps race names argbs [look race_code]) -> cast
	;a race begun, said: its circuit's name, its laps, 0 none, its plan,
	;(circuit-plan), each car's name and colour, in the order of its cars,
	;the car to look at first, the player's of a game, and the race's code,
	;its game's session and its number in it, that one who watches knows it
	;by again, whenever it was watched before
	(defq c (elem-get race +race_circuit) cars (elem-get race +race_cars) plan (circuit-plan c)
		lap_len (. c :find :length) none (map (lambda (&ignore) 0) cars))
	(cast-say voice (cat (list :race_start name laps (n2i lap_len) (slice plan 0 +map_plan_lo)
		(map (const list) names argbs))
		(cond (race_code (list (ifn look 0) race_code)) (look (list look)) ('()))))
	(list voice names laps lap_len (* (n2d (. c :find :start)) (. c :find :step))
		(first (elem-get plan +map_plan_lo)) (second (elem-get plan +map_plan_lo))
		;each car's laps and sectors not yet seen, -2, and when each lap was
		;first begun, the leader's crossing, by its number
		(fill (list) (length cars) -2) (fill (list) (length cars) +double_0) (cat none) (cat none)
		(map (lambda (&ignore) :nil) cars) (map (lambda (&ignore) (list +double_0 +double_0)) cars) +double_0
		(fill (list) (length cars) -2) (fill (list) (length cars) +double_0) (Fmap 11)))

(defun cast-asked (cast i xy)
	; (cast-asked cast i xy)
	;what the driver of car i asked of it, its x and y
	(elem-set (elem-get cast +cast_asked) i xy))

(defun cast-laps (cast cars clock)
	; (cast-laps cast cars clock)
	;each car over the line since: its lap timed, its gap to the leader as
	;it crossed, the leader's crossing of that lap to its own, and said,
	;(:lap car lap ms gap); each car over a third of the lap since, its
	;sector timed and said, (:sector car sector ms n), n its count, which
	;tells one heard again from another; and its finish, a race
	;of laps. Where a car is first seen, on the grid, is no lap nor sector:
	;its clocks start as it first crosses, a lap timed line to line, never
	;from the grid, wherever round the circuit that is
	(enum-bind +cast cast voice laps lap_len line laps_done lap_start lap_last lap_best finish sectors_done sector_start lead_at)
	(each (lambda (car)
			(defq i (!) rel (- (elem-get car +car_s) line)
				k (n2i (floor (/ rel lap_len))) q (n2i (floor (/ (* rel +double_3) lap_len)))
				done (elem-get laps_done i) sector (elem-get sectors_done i))
			(cond
				((= done -2) (elem-set laps_done i k) (elem-set lap_start i +double_-1))
				((> k done)
					(unless (. lead_at :find k) (. lead_at :insert k clock))
					(when (>= (elem-get lap_start i) +double_0)
						(defq lap (n2i (* (- clock (elem-get lap_start i)) +cast_milli)))
						(elem-set lap_last i lap)
						(elem-set lap_best i (if (= (elem-get lap_best i) 0) lap (min lap (elem-get lap_best i))))
						(cast-say voice (list :lap i k lap (n2i (* (- clock (. lead_at :find k)) +cast_milli)))))
					(elem-set lap_start i clock)
					(elem-set laps_done i k)
					(and (> laps 0) (>= k laps) (not (elem-get finish i)) (elem-set finish i clock))))
			(cond
				((= sector -2) (elem-set sectors_done i q) (elem-set sector_start i +double_-1))
				((> q sector)
					(if (>= (elem-get sector_start i) +double_0)
						(cast-say voice (list :sector i (% (+ q 2) 3)
							(n2i (* (- clock (elem-get sector_start i)) +cast_milli)) q)))
					(elem-set sector_start i clock)
					(elem-set sectors_done i q))))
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

(defun cast-frame (cast race clock &optional day)
	; (cast-frame cast race clock [day])
	;each car said, as :race says it, a +racer of lib/nav/race_records.inc, if
	;a quarter second has gone since the last, and the race's time of day,
	;minutes past midnight, if it has one, (day-clock); and those come to
	;watch told all
	(defq cars (elem-get race +race_cars))
	(when (>= clock (elem-get cast +cast_say_at))
		(elem-set cast +cast_say_at (+ clock +cast_every))
		(enum-bind +cast cast voice laps lap_len line lo_x lo_z laps_done lap_last lap_best finish asked)
		(defq order (cast-order cast cars) places (map (lambda (&ignore) 0) cars) lead (elem-get cars (first order))
			lead_s (elem-get lead +car_s) lead_f (elem-get finish (first order)))
		(each (# (elem-set places %0 (inc (!)))) order)
		(cast-say voice (cat (list :race (n2i (* clock +cast_milli)) (map (lambda (car)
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
			cars)) (if day (list day) '()))))
	(unless (eql (first (elem-get cast +cast_voice)) :record) (watch-poll (elem-get cast +cast_voice))))

(defun cast-end (cast cars)
	; (cast-end cast cars)
	;the result said: each car by its place, its time home, 0 not home, its
	;best lap and its touches
	(enum-bind +cast cast voice names lap_best finish)
	(cast-say voice (list :race_end (map (lambda (i)
			(defq f (elem-get finish i))
			(list (inc (!)) (elem-get names i) (if f (n2i (* f +cast_milli)) 0) (elem-get lap_best i)
				(elem-get (elem-get cars i) +car_touch)))
		(cast-order cast cars)))))

(defun cast-home? (cast)
	; (cast-home? cast) -> :t | :nil
	;every car home, a race of laps
	(every (# %0) (elem-get cast +cast_finish)))
