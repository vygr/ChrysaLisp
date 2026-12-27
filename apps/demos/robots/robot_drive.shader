;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, what a robot's motors are to do, a kernel, an index for each robot,
; ./school.inc: a trot, two legs across from each other at a time, steered
; for its course, as fast as it is asked, and what its act adds to that, how far on and how high
; each foot is, how long and how quick a stride is, and how hard it turns.
; An act of nothing is the trot and no more. One on wheels does not step: they
; turn as its stride would have gone. One on two wheels would fall, so those go to be
; under it, and to go on faster it tips that way first. One on two feet pushes with
; its toes against the way it tips, lays its feet as the ground slopes, and steps on
; to catch itself
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed_rows.inc")
(import "./rows.inc")

;what each did, lib/nn/rl_gpu.inc's, its first numbers an +act, what each keeps,
;a +keep, and what its motors are told, a +aim_row for each joint
(defbuffer told :float :read)
(defbuffer minds :float :write)
(defbuffer aims :float :write)
;the kinds, a +plan each
(defbuffer plans :float :read)

;the kind these are, the first of them and how far apart they are, of all there
;are: the rows of told are of these alone
(definput :int kind 0)
(definput :int thing_from 0)
(definput :int thing_step 1)

(definput :int told_from 0)
(definput :int told_row 0)
;how long till it is told again, seconds
(definput :float dt 0.0167)
;1 to go along its course, 0 to stand where it is
(definput :float go 1.0)

(defconst pi "3.1415926536"
	;how hard it turns for how far astray it is, and how much of its stride, its
	;turn and its tempo an act may add; and how much of what it may do with its
	;feet it has to stand with, that has all of it at its fastest
	turn_hard 1.6 stride_more 0.7 turn_more 0.7 tempo_more 0.35 feet_least 0.25
	;one on two wheels: how hard it goes after where it tips, metres a second a
	;second for a radian, and for how fast it does; how far it tips to go so much
	;faster, and at most; and how long till it is asked again
	poise_tip 140.0 poise_by 14.0 poise_lean 0.1 poise_most 0.22 poise_dt 0.0333
	;and how much of what would tip it over to a side it turns with, at the speed
	;it goes, its wheels as far apart as they are and it as high
	round_most 0.8 gravity 9.81
	;one on two feet: how far its toes go down for how far it tips, and for
	;how fast; and how far on its feet are put for each metre a second it is
	;faster than its stride, and at most
	toes_by 0.5 toes_soon 0.03 catch_by 0.08 catch_most 0.12
	;and how far it twists on the foot it stands on to turn as hard as it can,
	;radians, the other foot brought round as much for the next
	twist_by -0.15
	;and how far its act may lean an ankle, that of +act_on for a leg it
	;has not got, radians
	ankle_more 0.2)

(defun aim-put :int (:int i :float a b twist most stiff damp)
	(elem-set aims (+ i +aim_row_a) a)
	(elem-set aims (+ i +aim_row_b) b)
	(elem-set aims (+ i +aim_row_twist) twist)
	(elem-set aims (+ i +aim_row_most) most)
	(elem-set aims (+ i +aim_row_stiff) stiff)
	(elem-set aims (+ i +aim_row_damp) damp)
	i)

(defun act-of :float (:int i)
	(* go (clamp (elem-get told i) (- +act_most) +act_most)))

(defun main :void (:int row)
	(defq thing (+ thing_from (* row thing_step)) m (* thing +keep_size) t (+ told_from (* row told_row)) first (* thing +robot_joint_size +aim_row_size) p (* kind +plan_size)
		turn (* go (clamp (- (* turn_more (act-of (+ t +act_turn))) (* turn_hard (elem-get minds (+ m +keep_astray)))) -1.0 1.0))
		pace (elem-get minds (+ m +keep_pace)) feet (mix feet_least 1.0 (min 1.0 (abs pace)))
		stride (* go pace (- 1.0 (abs turn)) (+ 1.0 (* stride_more (act-of (+ t +act_stride)))))
		phase (fract (+ (elem-get minds (+ m +keep_phase)) (* dt (elem-get plans (+ p +plan_strides)) (+ 1.0 (* tempo_more (act-of (+ t +act_tempo)))))))
		upper (elem-get plans (+ p +plan_upper)) lower (elem-get plans (+ p +plan_lower)) leg_far (elem-get plans (+ p +plan_leg_far)) leg_near (elem-get plans (+ p +plan_leg_near))
		most (elem-get plans (+ p +plan_leg_most)) stiff (elem-get plans (+ p +plan_leg_stiff)) damp (elem-get plans (+ p +plan_leg_damp)) roll (elem-get plans (+ p +plan_roll))
		legs (int (elem-get plans (+ p +plan_legs))) quick (elem-get plans (+ p +plan_quick)) poise 0.0 toes 0.0 catch 0.0)
	(when (and (= legs 2) (> roll 0.0))
		(defq apart (abs (elem-get plans (+ p +plan_stand (* 3 +robot_part_legs)))) hard (/ (* round_most gravity apart apart) (* (elem-get plans (+ p +plan_up)) quick (max 0.5 (abs (elem-get minds (+ m +keep_along)))))))
		(setq turn (clamp turn (- hard) hard) stride (* go pace (- 1.0 (abs turn)) (+ 1.0 (* stride_more (act-of (+ t +act_stride))))))
		;its wheels on by what is left of its stride, once it is as fast as that
		(defq tip (elem-get minds (+ m +keep_tip)) tip_by (elem-get minds (+ m +keep_tip_by)) along (elem-get minds (+ m +keep_along)) round_of (/ quick roll)
			;up a slope it leans on by what its wheels are pulled back by
			lean (+ (clamp (* poise_lean (- (* quick stride) along)) (- poise_most) poise_most) (/ (* round_of (sin (elem-get minds (+ m +keep_slope)))) (- (elem-get plans (+ p +plan_up)) round_of))) axle (- along (* tip_by (- (elem-get plans (+ p +plan_up)) round_of))))
		(setq poise (- (/ (+ axle (* poise_dt (+ (* poise_tip (- tip lean)) (* poise_by tip_by)))) round_of) tip_by (* roll stride))))
	(when (and (= legs 2) (<= roll 0.0))
		(setq toes (+ (* toes_by (elem-get minds (+ m +keep_tip))) (* toes_soon (elem-get minds (+ m +keep_tip_by))))
			catch (* go (clamp (* catch_by (- (elem-get minds (+ m +keep_along)) (* quick stride))) (- catch_most) catch_most))))
	(elem-set minds (+ m +keep_phase) phase)
	(for (leg 0 +legs_most)
		(if (>= leg legs) (break))
		(defq side_stride (if (= (logand leg 1) 0) (- stride turn) (+ stride turn)) reach (* (elem-get plans (+ p +plan_step_far)) side_stride)
			round (fract (+ phase (elem-get plans (+ p +plan_phase leg)))) ahead (- 1.0 (* 4.0 round)) on 0.0 up 0.0)
		(when (>= round 0.5)
			(setq ahead (- (* 4.0 round) 3.0)
				;up from the ground and down on it at no speed
				up (* (elem-get plans (+ p +plan_step_high)) (min 1.0 (* 2.0 (+ (abs stride) (abs turn)))) 0.5 (- 1.0 (cos (* 4.0 pi (- round 0.5)))))))
		(setq on (+ (* reach ahead) catch (* feet (elem-get plans (+ p +plan_foot_on)) (act-of (+ t +act_on leg)))) up (+ up (* feet (elem-get plans (+ p +plan_foot_up)) (act-of (+ t +act_up leg)))))
		;and one on two feet puts them down as the ground slopes, the one before it higher
		(when (and (= legs 2) (<= roll 0.0))
			(defq slope (elem-get minds (+ m +keep_slope leg)))
			(setq up (+ up (* on (/ (sin slope) (cos slope))))))
		(defq down (max leg_near (- (elem-get plans (+ p +plan_stand_high)) up)) far (clamp (sqrt (+ (* on on) (* down down))) leg_near leg_far)
			knee (acos (clamp (/ (- (* far far) (+ (* upper upper) (* lower lower))) (* 2.0 upper lower)) -1.0 1.0))
			hip (- (atan2 (- on) down) (atan2 (* lower (sin knee)) (+ upper (* lower (cos knee))))) at (+ first (* leg +leg_joint_size +aim_row_size)) i 0)
		(setq i (aim-put (+ at (* +leg_joint_ankle +aim_row_size)) (if (> roll 0.0) (+ poise (* roll side_stride)) (- toes (+ hip knee) (if (= legs 2) (- (elem-get minds (+ m +keep_slope leg)) (* feet ankle_more (act-of (+ t +act_on 2 leg)))) 0.0))) 0.0 (if (and (= legs 2) (<= roll 0.0)) (* twist_by turn ahead) 0.0)
			(elem-get plans (+ p +plan_foot_most)) (elem-get plans (+ p +plan_foot_stiff)) (elem-get plans (+ p +plan_foot_damp))))
		(setq i (aim-put (+ at (* +leg_joint_hip +aim_row_size)) hip 0.0 0.0 most stiff damp))
		(setq i (aim-put (+ at (* +leg_joint_knee +aim_row_size)) knee 0.0 0.0 most stiff damp))))
