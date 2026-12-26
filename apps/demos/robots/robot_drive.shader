;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, what a robot's motors are to do, a kernel, an index for each robot,
; ./school.inc: a trot, two legs across from each other at a time, steered
; for its course, and what its act adds to that, how far on and how high
; each foot is, how long and how quick a stride is, and how hard it turns.
; An act of nothing is the trot and no more
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed_rows.inc")
(import "./rows.inc")

;what each did, lib/nn/rl_gpu.inc's, its first numbers an +act, what each keeps,
;a +keep, and what its motors are told, a +aim_row for each joint
(defbuffer told :float :read)
(defbuffer minds :float :write)
(defbuffer aims :float :write)

(definput :int told_from 0)
(definput :int told_row 0)
;how long till it is told again, seconds
(definput :float dt 0.0167)
;1 to go along its course, 0 to stand where it is
(definput :float go 1.0)

(defconst pi "3.1415926536"
	;how far a leg may reach, and how near, and how high its hip is over its
	;ankle as it stands
	leg_far 0.529 leg_near 0.12 stand_high 0.435
	;how high a foot is lifted, how far it goes each side of the hip, how many
	;strides a second, and how hard it turns for how far astray it is
	step_high 0.12 step_far 0.1 strides 3.5 turn_hard 1.6
	;how much of each an act may add
	foot_on 0.12 foot_up 0.14 stride_more 0.7 turn_more 0.7 tempo_more 0.35
	;the motors, how hard, how stiff and how slowed, and an ankle's
	leg_most 70.0 leg_stiff 500.0 leg_damp 8.0 ankle_most 8.0 ankle_stiff 20.0 ankle_damp 0.3)

(defun aim-put :int (:int i :float a b most stiff damp)
	(elem-set aims (+ i +aim_row_a) a)
	(elem-set aims (+ i +aim_row_b) b)
	(elem-set aims (+ i +aim_row_most) most)
	(elem-set aims (+ i +aim_row_stiff) stiff)
	(elem-set aims (+ i +aim_row_damp) damp)
	i)

(defun act-of :float (:int i)
	(* go (clamp (elem-get told i) (- +act_most) +act_most)))

(defun main :void (:int thing)
	(defq m (* thing +keep_size) t (+ told_from (* thing told_row)) first (* thing +robot_joint_size +aim_row_size)
		turn (* go (clamp (- (* turn_more (act-of (+ t +act_turn))) (* turn_hard (elem-get minds (+ m +keep_astray)))) -1.0 1.0))
		stride (* go (- 1.0 (abs turn)) (+ 1.0 (* stride_more (act-of (+ t +act_stride)))))
		phase (fract (+ (elem-get minds (+ m +keep_phase)) (* dt strides (+ 1.0 (* tempo_more (act-of (+ t +act_tempo))))))))
	(elem-set minds (+ m +keep_phase) phase)
	(for (leg 0 +robot_legs)
		(defq reach (* step_far (if (= (logand leg 1) 0) (- stride turn) (+ stride turn))) round (fract (+ phase (if (or (= leg 0) (= leg 3)) 0.0 0.5)))
			on (* reach (- 1.0 (* 4.0 round))) up 0.0)
		(when (>= round 0.5)
			(setq on (* reach (- (* 4.0 round) 3.0))
				;up from the ground and down on it at no speed
				up (* step_high (min 1.0 (* 2.0 (+ (abs stride) (abs turn)))) 0.5 (- 1.0 (cos (* 4.0 pi (- round 0.5)))))))
		(setq on (+ on (* foot_on (act-of (+ t +act_on leg)))) up (+ up (* foot_up (act-of (+ t +act_up leg)))))
		(defq down (max leg_near (- stand_high up)) far (clamp (sqrt (+ (* on on) (* down down))) leg_near leg_far)
			knee (acos (clamp (/ (- (* far far) (+ (* +robot_upper +robot_upper) (* +robot_lower +robot_lower))) (* 2.0 +robot_upper +robot_lower)) -1.0 1.0))
			hip (- (atan2 (- on) down) (atan2 (* +robot_lower (sin knee)) (+ +robot_upper (* +robot_lower (cos knee))))) at (+ first (* leg +leg_joint_size +aim_row_size)) i 0)
		(setq i (aim-put (+ at (* +leg_joint_ankle +aim_row_size)) (- (+ hip knee)) 0.0 ankle_most ankle_stiff ankle_damp))
		(setq i (aim-put (+ at (* +leg_joint_hip +aim_row_size)) hip 0.0 leg_most leg_stiff leg_damp))
		(setq i (aim-put (+ at (* +leg_joint_knee +aim_row_size)) knee 0.0 leg_most leg_stiff leg_damp))))
