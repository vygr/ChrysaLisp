(report-header "Batteries: guns that turn and lift on what carries them, over what is in the way and never through it")

(import "lib/physics/battery.inc")

;a host, a floor with a post on it ahead of a gun, that stands on the floor
(defq +bat_near 0.001d bat_0 (const (doubles 0d 0d 0d)) bat_dt (const (/ 1d 60d))
	;its house turns half a metre up, its gun at that height, a metre and a half
	;long and a tenth round
	bat_make (list 0 0.5d bat_0 1d 0d 0.5d 1.5d 0.1d (list 0d) 0.2d -0.09d 1.4d))
(defun bat-box (lo hi)
	; (bat-box lo hi) -> doubles
	;the corners of a box's twelve triangles
	(apply (const cat) (map (lambda (corners)
			(apply (const doubles) (map (# (elem-get (if (= (logand (>> %0 (% (!) 3)) 1) 0) lo hi) (% (!) 3))) (apply (const cat) (map (# (list %0 %0 %0)) corners)))))
		'((0 2 1) (1 2 3) (4 5 6) (5 7 6) (0 1 4) (1 5 4) (2 6 3) (3 6 7) (0 4 2) (2 4 6) (1 3 5) (3 7 5)))))
(defq bat_host (battery-host (cat (bat-box (doubles -4d -1d -4d) (doubles 4d 0d 4d))
		(bat-box (doubles -0.25d 0d -1.25d) (doubles 0.25d 1d -0.75d))) 3)
	bat_ways (battery-clear bat_make bat_0 +battery_y bat_host) bat_fire (battery-clear bat_make bat_0 +battery_y bat_host 10d)
	bat (battery-new bat_make bat_0 (battery-facing +battery_y) (battery-between bat_ways) (battery-between bat_fire) :mine))
(assert-list-eq "over the post ahead, and as low as it goes behind" '(:t :t) (list
	(> (first bat_ways) 0.25d)
	(< (elem-get bat_ways (/ +yaw_ways 2)) 0d)))
(assert-list-eq "it starts lifted over what is there, it keeps what is the app's" (list :t :mine) (list
	(= (elem-get bat +battery_lift) (battery-least (elem-get bat +battery_clear) 0d))
	(elem-get bat +battery_own)))
(defq bat_low 0)
(battery-turn bat +double_pi 0d 100d)
(times 300
	(battery-turn bat 0d 0d bat_dt)
	(if (< (elem-get bat +battery_lift) (- (battery-least (elem-get bat +battery_clear) (elem-get bat +battery_yaw)) (const (/ 1d 1000000d)))) (++ bat_low)))
(assert-list-eq "turned to the post it is never lower than is clear, and gets there" '(0 :t) (list
	bat_low
	(< (abs (elem-get bat +battery_yaw)) +bat_near)))
(bind '(yaw lift) (battery-aim bat bat_0 (quat-unity) (doubles -10d 10d 0d)))
(assert-true "a place to its left and up is a quarter round, and an eighth" (and (< (abs (- yaw (* +double_pi 0.5d))) +bat_near) (< (abs (- lift (* +double_pi 0.25d))) +bat_near)))
(bind '((at way)) (battery-muzzles bat bat_0 (quat-unity)))
(assert-list-eq "its end is ahead, over the post, its places are its base, its house and its guns" '(:t :t) (list
	(and (< (third at) -1d) (> (second at) 1d) :t)
	(= 3 (length (battery-places bat)))))

;between two ways the more it must lift for either; and turned past ways it can
;not face at all, a wall it can not lift over: the long way round, or not at
;all if there is one each way
(defun bat-walled (&rest walls)
	; (bat-walled way ...) -> doubles
	;how it lifts each way, as low as it goes but for those it can not face
	(battery-between (cat (doubles) (apply (const doubles) (map! (# (if (find (!) walls) 2d 0d)) '() 0 +yaw_ways)))))
(assert-list-eq "between two ways it lifts for the higher, on either side of it" (list 0d 2d 2d 0d)
	(progn (defq walled (bat-walled 20)) (map (# (battery-least walled (* (+ (n2d %0) 0.5d) +yaw_way))) '(18 19 20 21))))
(defq bat_to (* 30d +yaw_way))
(defun bat-round (ways)
	; (bat-round ways) -> (yaw through fast)
	;turned toward way 30 of them for ten seconds: where it is, and how many
	;frames it was where it can not face, and turned faster than its make does
	(defq bat (battery-new bat_make bat_0 (battery-facing +battery_y) ways ways) through 0 fast 0 most (+ (* (elem-get bat_make +make_rate) bat_dt) (const (/ 1d 1000000d))))
	(times 600
		(defq was (elem-get bat +battery_yaw))
		(battery-turn bat bat_to 0d bat_dt)
		(if (> (abs (rig-slew 0d (- (elem-get bat +battery_yaw) was) +double_pi)) most) (++ fast))
		(if (> (battery-least ways (elem-get bat +battery_yaw)) (elem-get bat_make +make_top)) (++ through)))
	(list (n2i (+ (/ (elem-get bat +battery_yaw) +yaw_way) 0.5d)) through fast))
(assert-list-eq "past what it can not face it goes the long way, no faster than it does, and with it on both sides stays" '((30 0 0) (0 0 0))
	(map (const bat-round) (list (bat-walled 20) (bat-walled 20 50))))
