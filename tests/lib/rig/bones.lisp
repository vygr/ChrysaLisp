;assures lib/rig/gait
(report-header "Rig: a machine's bones, where each is, a turret's aim, a limb that reaches, one shot off, and feet that never slide")

(import "lib/rig/bones.inc")
(import "lib/rig/gait.inc")

(defq +tr_near (/ +double_1 (n2d 1000000)) +tr_hundred (n2d 100) +tr_zero (doubles +double_0 +double_0 +double_0))

(defun tr-at? (a b)
	; (tr-at? a b) -> :t | :nil
	(< (vec-length (nums-sub a b)) +tr_near))

;a turret's aim: straight ahead nothing, a place to the left a quarter
;turn, one over it lifted a quarter, one behind half round; and its slew
;the short way, past half round, no further than it turns
(defun tr-aim? (at turn lift)
	; (tr-aim? at turn lift) -> :t | :nil
	(bind '(t l) (rig-aim at))
	(and (< (abs (- t turn)) +tr_near) (< (abs (- l lift)) +tr_near)))
(assert-true "a place ahead is no turn or lift" (tr-aim? (doubles +double_0 +double_0 +double_-5) +double_0 +double_0))
(assert-true "a place to the left a quarter turn" (tr-aim? (doubles +double_-5 +double_0 +double_0) +double_hpi +double_0))
(assert-true "a place to the right a quarter back" (tr-aim? (doubles +double_5 +double_0 +double_0) (neg +double_hpi) +double_0))
(assert-true "a place over ahead lifted an eighth" (tr-aim? (doubles +double_0 +double_2 +double_-2) +double_0 (/ +double_hpi +double_2)))
(assert-true "a place behind half round" (< (abs (- (abs (first (rig-aim (doubles +double_0 +double_0 +double_5)))) +double_pi)) +tr_near))
(assert-true "a slew no further than it turns" (= (rig-slew +double_0 +double_2 +double_1/2) +double_1/2))
(assert-true "a slew that gets there" (= (rig-slew +double_0 +double_1/4 +double_1/2) +double_1/4))
(assert-true "a slew back" (= (rig-slew +double_0 +double_-2 +double_1/2) +double_-1/2))
(assert-true "a slew the short way, past half round" (> (rig-slew +double_3 +double_-3 +double_1/10) +double_3))

;a tank: a turret on a hull, a gun on the turret, ten ahead its muzzle
(defq tr_bones (bones-make (list (list :hull :nil +tr_zero) (list :turret :hull (doubles +double_0 +double_2 +double_0))
		(list :gun :turret (doubles +double_0 +double_1 +double_-1)) (list :wheel :hull (doubles +double_3 +double_0 +double_0))))
	tr_rig (Rig tr_bones) tr_muzzle (doubles +double_0 +double_0 +double_-10) tr_at (doubles +double_5 +double_0 +double_5))
(. tr_rig :pose tr_at (quat-unity))
(assert-true "the muzzle of a tank as it is made, ahead" (tr-at? (. tr_rig :place :gun tr_muzzle) (doubles +double_5 +double_3 +double_-6)))
;its turret turned a quarter left, and the gun with it
(. tr_rig :turn :turret (quat-axis-angle +rig_up +double_hpi))
(. tr_rig :pose tr_at (quat-unity))
(assert-true "the muzzle goes with the turret" (tr-at? (. tr_rig :place :gun tr_muzzle) (doubles +double_-6 +double_3 +double_5)))
(assert-true "the hull's wheel does not" (tr-at? (. tr_rig :place :wheel) (doubles +double_8 +double_0 +double_5)))
;a ball joint: a way it lets be is as it is, one too far over is brought back
;to as far as it goes, the same way over
(assert-true "a ball joint lets a way be that is near enough" (tr-at? (limb-within (vec-norm (doubles +double_1/10 +double_1 +double_0)) +rig_up +double_1/2) (vec-norm (doubles +double_1/10 +double_1 +double_0))))
(assert-true "and no further over than it goes" (tr-at? (limb-within +rig_right +rig_up +double_1/2) (doubles (sin +double_1/2) (cos +double_1/2) +double_0)))
;its turret held by something else, tipped onto its back and up in the air:
;the gun on it goes with it, the hull and its wheel do not
(. tr_rig :pose tr_at (quat-unity) (list :nil (list (doubles +double_0 +double_9 +double_0) (quat-axis-angle +rig_right +double_hpi)) :nil :nil))
(assert-true "a bone that is held is where it is held" (tr-at? (. tr_rig :place :turret) (doubles +double_0 +double_9 +double_0)))
(assert-true "and what is on it goes with it" (tr-at? (. tr_rig :place :gun) (doubles +double_0 +double_10 +double_1)))
(assert-true "the rest is as it was" (tr-at? (. tr_rig :place :wheel) (doubles +double_8 +double_0 +double_5)))
(. tr_rig :pose tr_at (quat-unity))
(assert-true "the gun looks left" (tr-at? (. tr_rig :way :gun) (doubles +double_-1 +double_0 +double_0)))
;the hull turned back a quarter, the gun ahead again
(. tr_rig :pose tr_at (quat-axis-angle +rig_up (neg +double_hpi)))
(assert-true "the hull turned, all on it turned" (tr-at? (. tr_rig :way :gun) (doubles +double_0 +double_0 +double_-1)))
;the turret shot off takes its gun
(assert-list-eq "the turret off, and its gun" '(:turret :gun) (map (const first) (. tr_rig :off :turret)))
(assert-eq "off but the once" 0 (length (. tr_rig :off :turret)))
(assert-true "what it was on is on" (and (. tr_rig :on? :hull) (not (. tr_rig :on? :gun))))
(defq tr_on 0)
(. tr_rig :each (lambda (&ignore) (++ tr_on)))
(assert-eq "two bones still on" 2 tr_on)

;a limb reaches a place it can, its bones as long as they are, bent ahead
(defq tr_from (doubles +double_0 +double_6 +double_0) tr_to (doubles +double_1 +double_1 +double_-1) tr_way (doubles +double_0 +double_0 +double_-1))
(bind '(tr_knee tr_foot) (limb-reach tr_from tr_to +double_3 +double_3 tr_way))
(assert-true "a limb's end where it reached for" (tr-at? tr_foot tr_to))
(assert-true "its bones as long as they are" (and (< (abs (- (vec-dist tr_from tr_knee) +double_3)) +tr_near) (< (abs (- (vec-dist tr_knee tr_foot) +double_3)) +tr_near)))
(assert-true "its knee ahead" (< (third tr_knee) (/ (third tr_to) +double_2)))
(bind '(& tr_foot) (limb-reach tr_from (doubles +double_0 (const (n2d -20)) +double_0) +double_3 +double_3 tr_way))
(assert-true "too far, it goes as far as it can" (and (< (vec-dist tr_from tr_foot) +double_6) (> (vec-dist tr_from tr_foot) (const (n2d 5.9)))))
;a bone turned from one place to another goes there
(defq tr_turn (limb-turn tr_from tr_knee tr_way))
(assert-true "a limb's bone goes down to its joint" (tr-at? (nums-add tr_from (quat-vec3-rot tr_turn (doubles +double_0 +double_-3 +double_0))) tr_knee))

;legs of the rig reach the same, the lower joined on at the knee
(defq tr_legs (Rig (bones-make (list (list :hips :nil +tr_zero) (list :thigh :hips +tr_zero) (list :shin :thigh (doubles +double_0 +double_-3 +double_0))
		(list :foot :shin (doubles +double_0 +double_-3 +double_0))))))
(. tr_legs :pose tr_from (quat-unity))
(. tr_legs :reach :thigh :shin tr_to tr_way :foot)
(assert-true "the rig's foot is where it reached" (tr-at? (. tr_legs :place :foot) tr_to))
(assert-true "its shin ends at its foot" (tr-at? (. tr_legs :place :shin (doubles +double_0 +double_-3 +double_0)) tr_to))
(assert-true "its thigh ends at its knee" (tr-at? (. tr_legs :place :thigh (doubles +double_0 +double_-3 +double_0)) (. tr_legs :place :shin)))

;a walk over ground that rises, 8 m a second for 10 s: a foot that stands
;does not move, each lands on the ground, the two in turn, and none is
;further from under the body than its legs reach
(defq tr_gait (Gait +double_1 +double_4 +double_1 +double_6) tr_ground (lambda (x z) (* z +double_-1/20))
	tr_dt (const (/ +double_1 (n2d 60))) tr_x +double_0 tr_z +double_0 tr_lands (list) tr_slid 0 tr_off 0 tr_wide +double_0 tr_low +tr_hundred tr_high +double_0)
(. tr_gait :stand tr_x tr_z +double_0 tr_ground)
(times 600
	(setq tr_z (- tr_z (* +double_8 tr_dt)))
	(defq tr_was (map (const first) (. tr_gait :feet)))
	(when (defq tr_landed (. tr_gait :step tr_x tr_z +double_0 +double_8 tr_dt tr_ground))
		(push tr_lands (first tr_landed))
		(if (> (abs (- (second (second tr_landed)) (tr_ground (first (second tr_landed)) (third (second tr_landed))))) +tr_near) (++ tr_off)))
	(defq tr_swings (get :swing tr_gait))
	(each (lambda ((at &ignore) was)
			(and tr_swings (/= (first tr_swings) (!)) (not tr_landed) (not (tr-at? at was)) (++ tr_slid))
			(setq tr_wide (max tr_wide (abs (- (third at) tr_z)))))
		(. tr_gait :feet) tr_was)
	(bind '(tr_hips tr_lean) (. tr_gait :hips tr_x tr_z))
	(defq tr_over (- (second tr_hips) (tr_ground tr_x tr_z)))
	(setq tr_low (min tr_low tr_over) tr_high (max tr_high tr_over)))
(assert-true (cat "a step each half second: " (str (length tr_lands))) (<= 19 (length tr_lands) 21))
(assert-true "the feet in turn" (every (# (or (= (!) 0) (/= %0 (elem-get tr_lands (dec (!)))))) tr_lands))
(assert-eq "no foot that stands slides" 0 tr_slid)
(assert-eq "each lands on the ground" 0 tr_off)
(assert-true (cat "a foot within its stride of the body, cm: " (str (n2i (* tr_wide +tr_hundred)))) (< tr_wide +double_3))
(assert-true (cat "the hips ride as high over the ground, cm: " (str (n2i (* tr_low +tr_hundred))) " to " (str (n2i (* tr_high +tr_hundred)))) (and (> tr_low (const (n2d 5.4))) (< tr_high (const (n2d 6.4)))))

;turned where it stands it steps round, then stands still
(setq tr_lands (list))
(times 600
	(if (defq tr_landed (. tr_gait :step tr_x tr_z +double_hpi +double_0 tr_dt tr_ground)) (push tr_lands (!))))
(assert-true (cat "it steps round and is done: " (str (length tr_lands))) (and (<= 2 (length tr_lands) 5) (not (get :swing tr_gait))))
(assert-true "its feet as it faces" (every (lambda ((& yaw &ignore)) (< (abs (- yaw +double_hpi)) +double_1/5)) (. tr_gait :feet)))
