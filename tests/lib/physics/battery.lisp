(report-header "Batteries: guns that turn and lift on what carries them, over what is in the way and never through it")

(import "lib/physics/battery.inc")

;a host, a floor with a post on it ahead of a gun, that stands on the floor
(defq +bat_near (n2d 0.001) bat_0 (const (doubles +double_0 +double_0 +double_0)) bat_dt (const (/ +double_1 (n2d 60)))
	;its house turns half a metre up, its gun at that height, a metre and a half
	;long and a tenth round
	bat_make (list 0 +double_1/2 bat_0 +double_1 +double_0 +double_1/2 (const (n2d 1.5)) +double_1/10 (list +double_0) +double_1/5 (const (n2d -0.09)) (const (n2d 1.4))))
(defun bat-box (lo hi)
	; (bat-box lo hi) -> doubles
	;the corners of a box's twelve triangles
	(apply (const cat) (map (lambda (corners)
			(apply (const doubles) (map (# (elem-get (if (= (logand (>> %0 (% (!) 3)) 1) 0) lo hi) (% (!) 3))) (apply (const cat) (map (# (list %0 %0 %0)) corners)))))
		'((0 2 1) (1 2 3) (4 5 6) (5 7 6) (0 1 4) (1 5 4) (2 6 3) (3 6 7) (0 4 2) (2 4 6) (1 3 5) (3 7 5)))))
(defq bat_host (battery-host (cat (bat-box (doubles +double_-4 +double_-1 +double_-4) (doubles +double_4 +double_0 +double_4))
		(bat-box (doubles +double_-1/4 +double_0 (const (n2d -1.25))) (doubles +double_1/4 +double_1 (const (n2d -0.75))))) 3)
	bat_ways (battery-clear bat_make bat_0 +battery_y bat_host) bat_fire (battery-clear bat_make bat_0 +battery_y bat_host +double_10)
	bat (battery-new bat_make bat_0 (battery-facing +battery_y) (battery-between bat_ways) (battery-between bat_fire) :mine))
(assert-eq "two boxes of twelve triangles each" 24 (length bat_host))
(assert-true "over the post ahead" (> (first bat_ways) +double_1/4))
(assert-true "and as low as it goes behind" (< (elem-get bat_ways (/ +yaw_ways 2)) +double_0))
(assert-true "it starts lifted over what is there" (= (elem-get bat +battery_lift) (battery-least (elem-get bat +battery_clear) +double_0)))
(assert-eq "it keeps what is the app's" :mine (elem-get bat +battery_own))
(defq bat_low 0)
(battery-turn bat +double_pi +double_0 (const (n2d 100)))
(times 300
	(battery-turn bat +double_0 +double_0 bat_dt)
	(if (< (elem-get bat +battery_lift) (- (battery-least (elem-get bat +battery_clear) (elem-get bat +battery_yaw)) (const (/ +double_1 (n2d 1000000))))) (++ bat_low)))
(assert-eq "turned to the post it is never lower than is clear" 0 bat_low)
(assert-true "and gets there" (< (abs (elem-get bat +battery_yaw)) +bat_near))
(bind '(yaw lift) (battery-aim bat bat_0 (quat-unity) (doubles +double_-10 +double_10 +double_0)))
(assert-true "a place to its left and up is a quarter round, and an eighth" (and (< (abs (- yaw (* +double_pi +double_1/2))) +bat_near) (< (abs (- lift (* +double_pi +double_1/4))) +bat_near)))
(bind '((at way)) (battery-muzzles bat bat_0 (quat-unity)))
(assert-true "its end is ahead, over the post" (and (< (third at) +double_-1) (> (second at) +double_1)))
(assert-true "its places are its base, its house and its guns" (= 3 (length (battery-places bat))))
