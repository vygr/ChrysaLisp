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
(assert-list-eq "over the post ahead, and as low as it goes behind" '(:t :t) (list
	(> (first bat_ways) +double_1/4)
	(< (elem-get bat_ways (/ +yaw_ways 2)) +double_0)))
(assert-list-eq "it starts lifted over what is there, it keeps what is the app's" (list :t :mine) (list
	(= (elem-get bat +battery_lift) (battery-least (elem-get bat +battery_clear) +double_0))
	(elem-get bat +battery_own)))
(defq bat_low 0)
(battery-turn bat +double_pi +double_0 (const (n2d 100)))
(times 300
	(battery-turn bat +double_0 +double_0 bat_dt)
	(if (< (elem-get bat +battery_lift) (- (battery-least (elem-get bat +battery_clear) (elem-get bat +battery_yaw)) (const (/ +double_1 (n2d 1000000))))) (++ bat_low)))
(assert-list-eq "turned to the post it is never lower than is clear, and gets there" '(0 :t) (list
	bat_low
	(< (abs (elem-get bat +battery_yaw)) +bat_near)))
(bind '(yaw lift) (battery-aim bat bat_0 (quat-unity) (doubles +double_-10 +double_10 +double_0)))
(assert-true "a place to its left and up is a quarter round, and an eighth" (and (< (abs (- yaw (* +double_pi +double_1/2))) +bat_near) (< (abs (- lift (* +double_pi +double_1/4))) +bat_near)))
(bind '((at way)) (battery-muzzles bat bat_0 (quat-unity)))
(assert-list-eq "its end is ahead, over the post, its places are its base, its house and its guns" '(:t :t) (list
	(and (< (third at) +double_-1) (> (second at) +double_1) :t)
	(= 3 (length (battery-places bat)))))

;between two ways the more it must lift for either; and turned past ways it can
;not face at all, a wall it can not lift over: the long way round, or not at
;all if there is one each way
(defun bat-walled (&rest walls)
	; (bat-walled way ...) -> doubles
	;how it lifts each way, as low as it goes but for those it can not face
	(battery-between (cat (doubles) (apply (const doubles) (map! (# (if (find (!) walls) +double_2 +double_0)) '() 0 +yaw_ways)))))
(assert-list-eq "between two ways it lifts for the higher, on either side of it" (list +double_0 +double_2 +double_2 +double_0)
	(progn (defq walled (bat-walled 20)) (map (# (battery-least walled (* (+ (n2d %0) +double_1/2) +yaw_way))) '(18 19 20 21))))
(defq bat_to (* (const (n2d 30)) +yaw_way))
(defun bat-round (ways)
	; (bat-round ways) -> (yaw through fast)
	;turned toward way 30 of them for ten seconds: where it is, and how many
	;frames it was where it can not face, and turned faster than its make does
	(defq bat (battery-new bat_make bat_0 (battery-facing +battery_y) ways ways) through 0 fast 0 most (+ (* (elem-get bat_make +make_rate) bat_dt) (const (/ +double_1 (n2d 1000000)))))
	(times 600
		(defq was (elem-get bat +battery_yaw))
		(battery-turn bat bat_to +double_0 bat_dt)
		(if (> (abs (rig-slew +double_0 (- (elem-get bat +battery_yaw) was) +double_pi)) most) (++ fast))
		(if (> (battery-least ways (elem-get bat +battery_yaw)) (elem-get bat_make +make_top)) (++ through)))
	(list (n2i (+ (/ (elem-get bat +battery_yaw) +yaw_way) +double_1/2)) through fast))
(assert-list-eq "past what it can not face it goes the long way, no faster than it does, and with it on both sides stays" '((30 0 0) (0 0 0))
	(map (const bat-round) (list (bat-walled 20) (bat-walled 20 50))))
