;assures lib/physics/gait
(report-header "Rig: a machine's bones, where each is, a turret's aim, a limb that reaches, one shot off, and feet that never slide")

(import "lib/physics/bones.inc")
(import "lib/physics/gait.inc")

(defq +tr_near (/ 1d 1000000d) +tr_hundred 100d +tr_zero (doubles 0d 0d 0d))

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
(assert-list-eq "a place to the left a quarter turn, to the right a quarter back, over ahead lifted an eighth, behind half round" '(:t :t :t :t) (list
	(if (tr-aim? (doubles -5d 0d 0d) +double_hpi 0d) :t)
	(if (tr-aim? (doubles 5d 0d 0d) (neg +double_hpi) 0d) :t)
	(if (tr-aim? (doubles 0d 2d -2d) 0d (/ +double_hpi 2d)) :t)
	(< (abs (- (abs (first (rig-aim (doubles 0d 0d 5d)))) +double_pi)) +tr_near)))
(assert-list-eq "a slew no further than it turns, a slew that gets there, a slew back, a slew the short way, past half round" '(:t :t :t :t) (list
	(= (rig-slew 0d 2d 0.5d) 0.5d)
	(= (rig-slew 0d 0.25d 0.5d) 0.25d)
	(= (rig-slew 0d -2d 0.5d) -0.5d)
	(> (rig-slew 3d -3d 0.1d) 3d)))

;a tank: a turret on a hull, a gun on the turret, ten ahead its muzzle
(defq tr_bones (bones-make (list (list :hull :nil +tr_zero) (list :turret :hull (doubles 0d 2d 0d))
		(list :gun :turret (doubles 0d 1d -1d)) (list :wheel :hull (doubles 3d 0d 0d))))
	tr_rig (Rig tr_bones) tr_muzzle (doubles 0d 0d -10d) tr_at (doubles 5d 0d 5d))
(. tr_rig :pose tr_at (quat-unity))
;its turret turned a quarter left, and the gun with it
(. tr_rig :turn :turret (quat-axis-angle +rig_up +double_hpi))
(. tr_rig :pose tr_at (quat-unity))
(assert-true "the muzzle goes with the turret" (tr-at? (. tr_rig :place :gun tr_muzzle) (doubles -6d 3d 5d)))
;its turret held by something else, tipped onto its back and up in the air:
;the gun on it goes with it, the hull and its wheel do not
(. tr_rig :pose tr_at (quat-unity) (list :nil (list (doubles 0d 9d 0d) (quat-axis-angle +rig_right +double_hpi)) :nil :nil))
(assert-list-eq "a bone that is held is where it is held, and what is on it goes with it, the rest is as it was" '(:t :t :t) (list
	(if (tr-at? (. tr_rig :place :turret) (doubles 0d 9d 0d)) :t)
	(if (tr-at? (. tr_rig :place :gun) (doubles 0d 10d 1d)) :t)
	(if (tr-at? (. tr_rig :place :wheel) (doubles 8d 0d 5d)) :t)))
;the hull turned back a quarter, the gun ahead again
(. tr_rig :pose tr_at (quat-axis-angle +rig_up (neg +double_hpi)))
(assert-true "the hull turned, all on it turned" (tr-at? (. tr_rig :way :gun) (doubles 0d 0d -1d)))
;the turret shot off takes its gun
(assert-list-eq "the turret off, and its gun" '(:turret :gun) (map (const first) (. tr_rig :off :turret)))
(assert-eq "off but the once" 0 (length (. tr_rig :off :turret)))
(assert-true "what it was on is on" (and (. tr_rig :on? :hull) (not (. tr_rig :on? :gun))))

;a limb reaches a place it can, its bones as long as they are, bent ahead
(defq tr_from (doubles 0d 6d 0d) tr_to (doubles 1d 1d -1d) tr_way (doubles 0d 0d -1d))
(bind '(tr_knee tr_foot) (limb-reach tr_from tr_to 3d 3d tr_way))
(assert-list-eq "a limb's end where it reached for, its bones as long as they are, its knee ahead" '(:t :t :t) (list
	(if (tr-at? tr_foot tr_to) :t)
	(and (< (abs (- (vec-dist tr_from tr_knee) 3d)) +tr_near) (< (abs (- (vec-dist tr_knee tr_foot) 3d)) +tr_near) :t)
	(< (third tr_knee) (/ (third tr_to) 2d))))
(bind '(& tr_foot) (limb-reach tr_from (doubles 0d -20d 0d) 3d 3d tr_way))
(assert-true "too far, it goes as far as it can" (and (< (vec-dist tr_from tr_foot) 6d) (> (vec-dist tr_from tr_foot) 5.9d)))
;a bone turned from one place to another goes there
(defq tr_turn (limb-turn tr_from tr_knee tr_way))
(assert-true "a limb's bone goes down to its joint" (tr-at? (nums-add tr_from (quat-vec3-rot tr_turn (doubles 0d -3d 0d))) tr_knee))

;legs of the rig reach the same, the lower joined on at the knee
(defq tr_legs (Rig (bones-make (list (list :hips :nil +tr_zero) (list :thigh :hips +tr_zero) (list :shin :thigh (doubles 0d -3d 0d))
		(list :foot :shin (doubles 0d -3d 0d))))))
(. tr_legs :pose tr_from (quat-unity))
(. tr_legs :reach :thigh :shin tr_to tr_way :foot)
(assert-list-eq "the rig's foot is where it reached, its shin ends at its foot, its thigh ends at its knee" '(:t :t :t) (list
	(if (tr-at? (. tr_legs :place :foot) tr_to) :t)
	(if (tr-at? (. tr_legs :place :shin (doubles 0d -3d 0d)) tr_to) :t)
	(if (tr-at? (. tr_legs :place :thigh (doubles 0d -3d 0d)) (. tr_legs :place :shin)) :t)))

;the ground a walk is over sees the names of who asked, not the walk's
(defun tr-ground-sees ()
	(defq side :mine rate :mine out (list) gait (Gait 1d 4d 1d 6d)
		ground (lambda (x z) (push out side rate) 0d))
	(. gait :step 0d 0d 0d 8d 0.1d ground)
	out)
(assert-true "the ground sees its caller's names" (every (# (eql %0 :mine)) (tr-ground-sees)))

;a walk over ground that rises, 8 m a second for 10 s: a foot that stands
;does not move, each lands on the ground, the two in turn, and none is
;further from under the body than its legs reach
(defq tr_gait (Gait 1d 4d 1d 6d) tr_ground (lambda (x z) (* z -0.05d))
	tr_dt (const (/ 1d 60d)) tr_x 0d tr_z 0d tr_lands (list) tr_slid 0 tr_off 0 tr_wide 0d tr_low +tr_hundred tr_high 0d)
(. tr_gait :stand tr_x tr_z 0d tr_ground)
(times 600
	(setq tr_z (- tr_z (* 8d tr_dt)))
	(defq tr_was (map (const first) (. tr_gait :feet)))
	(when (defq tr_landed (. tr_gait :step tr_x tr_z 0d 8d tr_dt tr_ground))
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
(assert-list-eq "no foot that stands slides, each lands on the ground" '(0 0) (list
	tr_slid
	tr_off))
(assert-true (cat "a foot within its stride of the body, cm: " (str (n2i (* tr_wide +tr_hundred)))) (< tr_wide 3d))
(assert-true (cat "the hips ride as high over the ground, cm: " (str (n2i (* tr_low +tr_hundred))) " to " (str (n2i (* tr_high +tr_hundred)))) (and (> tr_low 5.4d) (< tr_high 6.4d)))

;turned where it stands it steps round, then stands still
(setq tr_lands (list))
(times 600
	(if (defq tr_landed (. tr_gait :step tr_x tr_z +double_hpi 0d tr_dt tr_ground)) (push tr_lands (!))))
(assert-true (cat "it steps round and is done: " (str (length tr_lands))) (and (<= 2 (length tr_lands) 5) (not (get :swing tr_gait))))
(assert-true "its feet as it faces" (every (lambda ((& yaw &ignore)) (< (abs (- yaw +double_hpi)) 0.2d)) (. tr_gait :feet)))
