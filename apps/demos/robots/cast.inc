;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The race of the squad said as it is run, to any that watch it, the Telemetry
; app say: lib/task/watch.inc's, in the records of lib/nav/race_records.inc, that
; Drive says its own in. What a robot has that a car has not, how whole it is,
; its falls and how its fight goes, is in the terms of the race, +cast_terms.
;
; The race knows its laps and its order, ./race.inc, so all there is here is to
; say them; and the course seen from above, (course-map), a square a piece, its
; colour what kind it is, the lighter the higher.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")
(import "lib/nav/race_records.inc")
(import "./race.inc")

;a drone, on a map of the race; and each +side's core and drones, on one of a battle
(defq +drone_argb 0xffff3030 +side_argbs ''(0xff50a0ff 0xffff4838 0xffffc030))

;module
(env-push)

(defq ;how often the squad are said, seconds; the thousandths of one, the
	;decimetres of a metre, km/h of a metre a second; and the least speed a gap
	;is by, metres a second
	+cast_every +double_1/4 +cast_milli (n2d 1000) +cast_dm +double_10 +cast_kmh (n2d 3.6) +cast_least +double_1
	;what a robot has that a car has not, and what is graphed of one: its head to
	;the left or right of its way, how whole it is, and how far off the middle
	+cast_terms ''(:own ("whole" "falls" "downs" "shots" "landed" "wrecks" "helped") :traces ("head x" "whole y" "across") :marks "down" :kmh 10 :off 20)
	+cast_head (n2d 0.7)
	;the squares of the course from above, how far in from its edge each is, of
	;half its size, how far out from them the picture goes, metres; the colour of each +kind,
	;and how much of it is there at the ground, and more of it each level up
	+square_in (n2d 0.94) +square_out +double_2 +map_low (n2d 0.55) +map_more (n2d 0.13)
	+map_tones ''(0xe0c040 0x9aa4b4 0xc89858 0x9aa4b4 0x78b0d0 0x78b088 0xb0a088 0xb06860 0xc0a870 0xd06048 0xc890c0 0x70a0a0 0x8888c8 0xe0c040 0x606870))

(defun course-map (course)
	; (course-map course) -> (plan x z)
	;a course from above, lib/nav/race_plan.inc's, and where its corner is. It is turned
	;half round: the eye looks from the start on, so where that is is at the bottom
	(defq mids (map (const piece-middle) course) xs (map (const first) mids) zs (map (const third) mids) out (+ +piece_half +square_out)
		x0 (- (reduce (const min) xs) out) z0 (- (reduce (const min) zs) out) half (* +piece_half +square_in))
	(list (list :plan_turned (n2i (- (+ (reduce (const max) xs) out) x0)) (n2i (- (+ (reduce (const max) zs) out) z0))
		(map (lambda (piece (x high z))
				(defq bright (min +double_1 (+ +map_low (* +map_more (/ high +level_high)))) tone (elem-get +map_tones (elem-get piece +piece_kind)))
				(bind '(left right top foot) (map (const n2q) (list (- x half x0) (- (+ x half) x0) (- z half z0) (- (+ z half) z0))))
				(list :fill (reduce (# (+ (* %0 256) (n2i (* bright (n2d (logand (>> tone %1) 0xff)))))) '(16 8 0) 0xff)
					(path left top right top right foot left foot)))
			course mids))
		x0 z0))
;module

(defclass Cast (watch code) :nil
	; (Cast watch code) -> cast
	;what is said of the races of a game to those that watch it, its code told
	;from every other game's
	(def this :watch watch :code code :races 0 :race :nil :number 0 :stage +heat_ready :wait +double_0 :corner (list) :laps (list) :leads (list))

	(defmethod :begin (name course race look)
		; (. cast :begin name course race look) -> cast
		;a race on a course of a name is at its grid, one of the squad looked at
		(raise :watch :code :races)
		(defq runners (get :runners (get :squad race)))
		(bind '(plan &rest corner) (course-map course))
		(watch-say watch (list :race_start name (get :laps race) (n2i (course-long course)) plan
			(map (# (defq kind (get :kind %0)) (list (first (elem-get +crew_frames kind)) (look-argb kind))) runners)
			look (cat code "-" (str (++ races))) +cast_terms))
		(def this :races races :race race :number (get :number race) :stage (get :stage race) :wait +double_0 :corner corner
			:laps (map (const (lambda (&ignore) 0)) runners) :leads (list))
		this)

	(defmethod :step (dt name course race look minutes spots)
		; (. cast :step dt name course race look minutes spots) -> cast
		;on by dt, once the race has been: another begun, those over the line since,
		;the squad if it is time to say them again, with where the drones are,
		;spots, and who won
		(unless (and (eql race (get :race this)) (= (get :number race) (get :number this))) (. this :begin name course race look))
		(raise :watch :laps :leads :stage :wait)
		(defq runners (get :runners (get :squad race)) now (n2i (* (get :clock race) +cast_milli)))
		(each (lambda (runner had)
				(when (> (defq done (get :laps runner)) had)
					(elem-set laps (!) done)
					;the first over the line on each lap is who the rest are behind
					(if (> done (length leads)) (push leads now))
					(watch-say watch (list :lap (!) done (n2i (* (get :lap_last runner) +cast_milli)) (- now (elem-get leads (dec done)))))))
			runners (cat laps))
		(when (<= (setq wait (- wait dt)) +double_0)
			(setq wait +cast_every)
			(watch-say watch (list :race now (. this :racers course race) minutes (. this :others spots))))
		(when (/= stage (setq stage (get :stage race)))
			(if (= stage +heat_over)
				(watch-say watch (list :race_end (map (lambda (which)
						(defq runner (elem-get runners which) took (. race :time_of which))
						(list (inc (!)) (first (elem-get +crew_frames (get :kind runner))) (if took (n2i (* took +cast_milli)) 0)
							(n2i (* (get :lap_best runner) +cast_milli)) (elem-get (get :tally runner) +tally_struck)))
					(. race :order))))))
		(lower :stage :wait)
		this)

	(defmethod :others (spots)
		; (. cast :others spots) -> ((x z argb) ...)
		;the drones on the plan, decimetres
		(bind '(x0 z0) (get :corner this))
		(map (lambda (at) (list (n2i (* (- (first at) x0) +cast_dm)) (n2i (* (- (third at) z0) +cast_dm)) +drone_argb)) spots))

	(defmethod :racers (course race)
		; (. cast :racers course race) -> (racer ...)
		;each of the squad as it is, a +racer
		(defq runners (get :runners (get :squad race)) long (course-long course) places (map (const (lambda (&ignore) 0)) runners)
			round (get :laps race) gone (# (+ (* (n2d (get :laps %0)) long) (get :far %0))) order (. race :order)
			ahead (elem-get runners (first order)) ahead_took (. race :time_of (first order)))
		(bind '(x0 z0) (get :corner this))
		(each (# (elem-set places %0 (inc (!)))) order)
		(map (lambda (runner place)
				(defq far (get :far runner) world (get :world runner) at (. runner :place) mid (course-at course far) on (nums-sub (course-at course (+ far +double_1/10)) mid)
					vel (. world :vel 0) pace (vec-length vel) took (. race :time_of (!)) whole (- +double_1 (. runner :hurt)) tally (get :tally runner)
					;to its left, along the course
					turn (atan2 (first on) (third on)) left (doubles (cos turn) +double_0 (neg (sin turn))))
				(list place (min round (inc (get :laps runner))) (n2i (* (/ far long) +cast_milli)) (n2i (* (- (first at) x0) +cast_dm)) (n2i (* (- (third at) z0) +cast_dm))
					(n2i (* (/ turn +double_2pi) +cast_milli)) (n2i (* pace +cast_kmh))
					(cond
						((= place 1) 0)
						((and took ahead_took) (n2i (* (- took ahead_took) +cast_milli)))
						((n2i (* (/ (- (gone ahead) (gone runner)) (max pace +cast_least)) +cast_milli))))
					(n2i (* (get :lap_last runner) +cast_milli)) (n2i (* (get :lap_best runner) +cast_milli)) (elem-get tally +tally_struck)
					(n2i (* (vec-dot (nums-sub at mid) left) +cast_dm))
					(n2i (* (/ (get :look runner) +cast_head) +cast_milli)) (n2i (* (- (* whole +double_2) +double_1) +cast_milli))
					(if (or (> (get :down runner) +double_0) (> (get :wreck runner) +double_0)) 1 0) (n2i (gone runner)) (n2i (* far +cast_dm))
					;in the order of :own of +cast_terms
					(cat (list (cat (str (n2i (* whole (const (n2d 100))))) "%") (get :falls runner))
						(map (# (elem-get tally %0)) (list +tally_downs +tally_shots +tally_landed +tally_wrecks)) (list (get :helped runner)))))
			runners places))
)

;module
(export-symbols '(course-map))
(export-classes '(Cast))
(env-pop)
