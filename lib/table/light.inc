;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The light on a table and the time of its game: the sun and the moon by the
; day, the lamp as it gets dark, and how long each side has used. All of it is of
; the app's vars, ./vars.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/scalar.inc")
(import "././math/vector.inc")
(import "././gpu/day.inc")
(import "././gpu/app_view.inc")
(import "./vars.inc")

(defun table-three (nums)
	; (table-three (num num num)) -> doubles
	(apply (const doubles) (map (const n2d) nums)))

(defun table-ended? ()
	; (table-ended?) -> :t | :nil
	(/= (. match :ended) +ended_not))

(defun table-shown? ()
	; (table-shown?) -> :t | :nil
	;is it a game of others, by its names, and not one played here
	(nempty? (get :tags match)))

(defun table-clock-on? ()
	; (table-clock-on?) -> :t | :nil
	;does the clock go: from a game's first move to its end, while it is the last of it that is looked at, and as a
	;game of others plays itself, for how long each side's moves are here; but not for one that has its own times
	(cond
		(timed_at :nil)
		(auto (and (table-shown?) (not (. match :last?))))
		((and (> (get :at match) 0) (. match :last?) (not (table-ended?))))))

(defun table-time ()
	; (table-time)
	;the day goes on, and apart from it the time of the side to move, and both wait as the game is held, (table-run-flip)
	(defq now (pii-time) gone (- now day_seen))
	(setq day_seen now)
	(when (and running (not (hold-up?)))
		(setq day_at (+ day_at (/ (n2d gone) +double_second)))
		(when (table-clock-on?)
			(defq side (if (. match :black?) 1 0))
			(elem-set used side (+ (elem-get used side) gone)))))

(defun table-used ()
	; (table-used) -> (secs secs)
	(map (# (/ %0 +second)) used))

(defun table-used-said ()
	; (table-used-said) -> str
	;what each side has used, h:mm:ss
	(join (map (# (cat (str (/ %0 3600)) ":" (pad (% (/ %0 60) 60) 2 "0") ":" (pad (% %0 60) 2 "0"))) (table-used)) " - "))

(defun table-lamp-by-day ()
	; (table-lamp-by-day)
	;the lamp on or off, by how dark it is, the picture made anew with it
	(unless (eql lamp_on (defq on (> night +lamp_dark)))
		(setq lamp_on on still_time 0)
		(. lit :materials (table-materials set_on lamp_on (. game :stuffs set_on)))))

(defun table-light ()
	; (table-light) -> ((name val) ...)
	;the sun as the day has it, less and less till it is down, and then the moon, more and more, (day-state); and
	;the lamp while it is on
	(defq strong (vec-length sun) sunny (> (vec-dot sun sun_at) +double_0)
		room (lambda (by_day by_night)
			(defq has (nums-add (nums-scale (nums-add (nums-scale by_day +haze_in) (table-three *day_room*)) (- +double_1 night)) (nums-scale (table-three by_night) night)))
			(if lamp_on (nums-add has (table-three *lamp_room*)) has)))
	(list (list 'sun (vec-norm (nums-mul sun (const (doubles +double_1 +sky_lift +double_1)))))
		(list 'light (if sunny (nums-scale shine (* strong +sun_gain)) (nums-scale (table-three *moon_light*) strong)))
		(list 'haze (room haze *night_low*)) (list 'above (room above *night_high*))
		(list 'beam_at (const (doubles (n2d +table_lamp_x) (n2d (- +table_lamp_high 3)) +double_0))) (list 'beam_way (const (doubles +double_0 +double_-1 +double_0)))
		(list 'beam (if lamp_on (table-three *lamp_light*) (const (doubles +double_0 +double_0 +double_0))))
		(list 'backdrop +backdrop) (list 'about +vox_sky_air) (list 'far +far) (list 'night +double_0) (list 'water_clock +double_0) (list 'look +vox_look_all)))
