(report-header "Armour: the autopilot's gunner, which machine it takes on, its hand on the sight, its bursts, and a building when there is none")

(import "lib/gpu/charge.inc")
(import "apps/demos/armour/gunner.inc")
(import "././untrue_kit.inc")

;a machine stood still for it, as much of one as it asks of
(defclass Tg_unit (x z design) :nil
	(def this :x x :y +double_0 :z z :design design :life +double_10 :yaw +double_0 :speed +double_0)
	(defmethod :eye () (doubles (get :x this) +double_10 (get :z this))))

(defq tg_units (Emap) tg_eye (const (doubles +double_0 +double_8 +double_0)) tg_ahead (const (doubles +double_0 +double_0 +double_-1))
	tg_right (const (doubles +double_1 +double_0 +double_0)) tg_up (const (doubles +double_0 +double_1 +double_0))
	tg_now +double_0 tg_seen :t tg_place :nil tg_bolts :nil tg_missiles :nil tg_gunner :nil +tg_dt +double_1/20)

(defun tg-begin (&rest units)
	; (tg-begin unit ...)
	;a gunner afresh, its guns full, with these about
	(def tg_units :all units)
	(setq tg_now +double_0 tg_gunner (Gunner) tg_bolts (Charge (const (n2d 0.03)) (const (n2d 0.14)) +double_1/4 (const (n2d 0.35)))
		tg_missiles (Charge (const (n2d 0.17)) +double_1/4 +double_1/2 (const (n2d 0.08)))))

(defun tg-run (frames)
	; (tg-run frames) -> (bolts missiles moved)
	;so many frames: what it fired, and the most its hand moved in one
	(defq fired 0 sent 0 moved +double_0)
	(times frames
		(setq tg_now (+ tg_now +tg_dt))
		(. tg_bolts :step tg_now +tg_dt)
		(. tg_missiles :step tg_now +tg_dt)
		(defq was (. tg_gunner :stick))
		(bind '(bolt missile) (. tg_gunner :step +tg_dt tg_now tg_units tg_eye tg_ahead tg_right tg_up +double_1 +double_1/2
			(lambda (from to) tg_seen) (lambda () tg_place) tg_bolts tg_missiles))
		(setq moved (max moved (abs (- (first (. tg_gunner :stick)) (first was)))))
		(when (and bolt (. tg_bolts :ready? tg_now)) (. tg_bolts :spend tg_now) (++ fired))
		(when missile (. tg_missiles :spend tg_now) (++ sent)))
	(list fired sent moved))

;the nearest in sight, its sight put on it no quicker than a hand, and
;bolts alone at a scout while it has them
(defq tg_near (Tg_unit +double_10 (const (n2d -50)) 0) tg_far (Tg_unit +double_0 (const (n2d -120)) 2))
(tg-begin tg_far tg_near)
(bind '(tg_fired tg_sent tg_moved) (tg-run 40))
(assert-list-eq "what is not so of the nearest shot at" '() (untrue
	"it is the nearest" (eql (get :unit tg_gunner) tg_near)
	"fired at" (> tg_fired 5)
	"no missile at a scout" (= tg_sent 0)
	"the sight on it" (< (abs (- (first (. tg_gunner :stick)) +double_1/5)) (const (n2d 0.02)))
	"by a hand" (<= tg_moved (const (+ (* +double_3 +double_1/20) (n2d 0.0001))))))

;it stays with one lost sight of a moment, never firing at it, and then
;has none
(setq tg_seen :nil)
(tg-run 10)
(bind '(tg_fired tg_sent &ignore) (tg-run 10))
(assert-list-eq "none fired at what it can not see, still its for now, and then let go of" '(0 0 :t :nil)
	(list tg_fired tg_sent (eql (get :unit tg_gunner) tg_near) (progn (tg-run 60) (get :unit tg_gunner))))
(setq tg_seen :t)

;one behind: the sight to that side and nothing fired
(tg-begin (Tg_unit (const (n2d -20)) (const (n2d 60)) 1))
(bind '(tg_fired tg_sent &ignore) (tg-run 40))
(assert-list-eq "none at one behind, and the sight to its side" '(0 0 :t) (list tg_fired tg_sent (< (first (. tg_gunner :stick)) (neg +double_1/2))))

;missiles at the big, and a gun spent rests till it has some to fire
(tg-begin tg_far)
(bind '(tg_fired tg_sent &ignore) (tg-run 200))
(assert-list-eq "missiles too, and bolts in bursts" '(:t :t) (list (> tg_sent 3) (< tg_fired 70)))

;with none about, a building, and no more than three missiles at it
(tg-begin)
(assert-list-eq "nothing to shoot at" '(0 0) (slice (tg-run 60) 0 2))
(setq tg_place (doubles +double_0 +double_10 (const (n2d -90))))
(bind '(tg_fired tg_sent &ignore) (tg-run 80))
(assert-list-eq "a building, with bolts" '(3 :t) (list tg_sent (> tg_fired 0)))
