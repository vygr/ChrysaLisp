;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A day that goes round: by day the sun high, then dusk, its colours and
; the sun going down, night, the moon's light, and dawn. (day-state at)
; is the day so many seconds into it, the ways to the sun and the moon,
; the haze and the sky above, the light the land is lit by and how it
; shines off water, and how much it is night, what the shaders of a land
; under a sky are given, lib/gpu/shaders/day_sky.shader the sky's. The
; light the land is lit by and casts shadows from is the sun's till it is
; down, less and less, and then the moon's, more and more, and back at
; dawn: it never goes over the sky from the one to the other, which sent
; every shadow racing round. How strong it is is how long its way is, 1 all
; of it, so what is lit by (dot facing way) is lit less with no more said,
; and what goes along it, a ray or a map's view, takes it as (vec-norm).
; Its colour is warm by day, red at the ends and cool white
; by night; the sky's sun and the moon's phase are the sun's. (Day) is
; where an app's day is as it goes on, and the slider that shows it and
; that a hand moves it by.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/scalar.inc")

;how long the day, dusk, night and dawn are, seconds, and all of them;
;and the steps of a slider of the day
(defq +day_long (n2d 300) +dusk_long (n2d 60) +night_long (n2d 240) +dawn_long (n2d 60)
	+day_total (n2d 660) +day_steps (n2d 1000))

;module
(env-push)

;the sun's height at the day's ends and how high its arc, how far it falls
;at dusk and rises at dawn, where round it starts, how much of the dusk's
;glow is its own, and the least height of the moon by day
(defq +sun_low (n2d 0.12) +sun_arc (n2d 0.38) +sun_dusk (n2d 0.37) +sun_az_start (n2d 0.9)
	+dusk_glow (n2d 0.85) +moon_least (n2d 0.24)
	;how far into dusk the sun is down, and the least the light is, as it has a way
	+sun_down (/ +sun_low +sun_dusk) +light_least (n2d 0.001)
	;the colours of the day, each by day, by night, and at dusk and dawn:
	;the haze, the sky above, the light on the land, and how it shines
	+haze_day ''(0.74 0.80 0.86) +haze_night ''(0.05 0.07 0.13) +haze_dusk ''(0.95 0.60 0.38)
	+above_day ''(0.28 0.46 0.78) +above_night ''(0.01 0.02 0.07) +above_dusk ''(0.30 0.30 0.55)
	+light_day ''(1.0 1.0 1.0) +light_night ''(0.24 0.29 0.44) +light_dusk ''(1.0 0.68 0.48)
	+shine_day ''(1.0 0.94 0.80) +shine_night ''(0.80 0.90 1.15) +shine_dusk ''(1.25 0.60 0.30))

(defun day-round (at total)
	; (day-round at total) -> at
	;a time brought round into a day, from 0 up to total
	(- at (* total (floor (/ at total)))))

(defun day-blend (a b ka kb)
	; (day-blend a b ka kb) -> doubles
	;a times ka and b times kb, two ways or colours added
	(nums-add-scaled (nums-scale a ka) b kb))

(defun day-mix (day night dusk d k)
	; (day-mix day night dusk d k) -> doubles
	;a colour of the day, from day to night by d, and to dusk's by k
	(defq a (day-blend (doubles-of day) (doubles-of night) (- +double_1 d) d))
	(day-blend a (doubles-of dusk) (- +double_1 k) k))

(defun day-state (at)
	; (day-state at) -> (sun_at moon_way sun haze above daylight shine night)
	;the day at so many seconds into it, round and round: the way to the
	;sun, the way to the moon, the way the light comes from, the sun's or
	;the moon's, as long as it is strong, 1 or less, the colours of the haze, the sky above, the light on the
	;land and how it shines, and how much it is night, 0 to 1
	(setq at (day-round at +day_total))
	(defq d +double_0 g +double_0 e +double_0 r +double_0)
	(cond
		((< at +day_long)
			(setq e (+ +sun_low (* +sun_arc (sin (/ (* +double_pi at) +day_long))))))
		((< at (+ +day_long +dusk_long))
			(setq r (/ (- at +day_long) +dusk_long) d (ease-unit r) g (* +double_4 r (- +double_1 r)) e (- +sun_low (* +sun_dusk r))))
		((< at (+ +day_long +dusk_long +night_long))
			(setq d +double_1 r +double_1 e +double_-1/4))
		(:t ;dawn is dusk gone back over
			(setq r (- +double_1 (/ (- at +day_long +dusk_long +night_long) +dawn_long))
				d (ease-unit r) g (* +double_4 r (- +double_1 r)) e (- +sun_low (* +sun_dusk r)))))
	(defq az (+ +sun_az_start (/ (* +double_2pi at) +day_total)) ce (cos e)
		k (* g +dusk_glow)
		;the moon opposite the sun, full, up by night as the sun is down; by
		;day low in the sky, not set, the moon by day
		me (max (neg e) +moon_least) mce (cos me)
		moon_way (doubles (* mce (cos (+ az +double_pi))) (sin me) (* mce (sin (+ az +double_pi))))
		sun_at (doubles (* ce (cos az)) (sin e) (* ce (sin az))))
	(list sun_at moon_way (if (< r +sun_down)
			(nums-scale sun_at (max +light_least (- +double_1 (ease-unit (/ r +sun_down)))))
			(nums-scale moon_way (max +light_least (ease-unit (/ (- r +sun_down) (- +double_1 +sun_down))))))
		(day-mix +haze_day +haze_night +haze_dusk d k)
		(day-mix +above_day +above_night +above_dusk d k)
		(day-mix +light_day +light_night +light_dusk d k)
		(day-mix +shine_day +shine_night +shine_dusk d k)
		d))

(defun day-clock (at)
	; (day-clock at) -> minutes
	;the day so many seconds into it as a clock's time, minutes past
	;midnight: its day 07:00 to 19:00, dusk to 21:00, night to 05:00 and
	;dawn to 07:00
	(setq at (day-round at +day_total))
	(bind '(from long start span) (cond
		((< at +day_long) (list +double_0 +day_long 420 720))
		((< at (+ +day_long +dusk_long)) (list +day_long +dusk_long 1140 120))
		((< at (+ +day_long +dusk_long +night_long)) (list (+ +day_long +dusk_long) +night_long 1260 480))
		((list (+ +day_long +dusk_long +night_long) +dawn_long 300 120))))
	(% (+ start (n2i (/ (* (- at from) (n2d span)) long))) 1440))

(defclass Day (slider start slow &optional total) :nil
	; (Day slider start slow [total]) -> day
	;where a day is as an app goes on, and the slider of it, of +day_steps
	;steps, that shows it and that a hand moves it by. It started at start,
	;and goes slow times slower than the app's seconds: of (day-state)'s
	;day, or one of its own, total long, once round
	(def this :slider slider :start start :at start :slow slow :total (ifn total +day_total)
		:seconds +double_0 :dragged 0)

	(defmethod :at ()
		; (. day :at) -> at
		;where it was last, (:tick)
		(get :at this))

	(defmethod :tick (seconds)
		; (. day :tick seconds) -> at
		;where it is so many seconds on from when the app began, and its
		;slider put there, unless a hand has had it in the last second
		(raise :slider :total)
		(defq at (day-round (+ (/ seconds (get :slow this)) (get :start this)) total)
			step (n2i (/ (* at +day_steps) total)))
		(def this :seconds seconds :at at)
		(and (> (- (pii-time) (get :dragged this)) +second) (/= (get :value slider) step)
			(def (. slider :dirty) :value step))
		at)

	(defmethod :drag ()
		; (. day :drag) -> day
		;a hand has moved its slider: it goes on from there
		(def this :dragged (pii-time)
			:start (- (/ (* (n2d (get :value (get :slider this))) (get :total this)) +day_steps)
				(/ (get :seconds this) (get :slow this))))
		this)
	)

(defun day-on (seconds)
	; (day-on seconds)
	;the day as it is so many seconds on from where it started, of an app that
	;has it as day, a Day, put in its own vars, (day-state): sun_at moon_way sun
	;haze above daylight shine night
	(bind '(s m l h a d sh n) (day-state (. day :tick seconds)))
	(setq sun_at s moon_way m sun l haze h above a daylight d shine sh night n))

;module
(export-symbols '(day-state day-clock day-on))
(export-classes '(Day))
(env-pop)
