;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the names that Robots' kernels and its Lisp share: what a robot is made of,
; what it senses, does and keeps, how a piece of its course is told to it, and
; what it is asked. ./robot_sense.shader, ./robot_drive.shader, ./mind.inc,
; ./school.inc, ./plain.inc and ./course.inc import it. The rows of its body
; are lib/physics/jointed_rows.inc's, of its learning lib/nn/rl_rows.inc's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how long a square of a course is, metres; how high the middle of a robot's
;body is as it stands with its legs straight, and how long the two parts of a
;leg are, hip to knee and knee to ankle; how many legs it has; how far each
;number of an act may go; and how many places it feels the ground at, across
;and along
(defq +piece_metres 8.0 +robot_up 0.635 +robot_upper 0.28 +robot_lower 0.255 +robot_legs 4 +act_most 1.5
	+feel_across 3 +feel_along 7 +feel_places (* +feel_across +feel_along))

;the parts of a robot, its body and then those of each leg, and the joints of
;each leg, as ./plain.inc makes them
(enums +leg_part 0
	(enum upper lower foot))
(enums +leg_joint 0
	(enum ankle hip knee))
(enums +robot_part 0
	(enum body)
	(erange legs (* +robot_legs +leg_part_size)))
(enums +robot_joint 0
	(erange legs (* +robot_legs +leg_joint_size)))

;an act, what is added to its trot: how far on and how high each foot is, how
;long a stride is, how hard it turns, and how quick a stride is
(enums +act 0
	(erange on +robot_legs)
	(erange up +robot_legs)
	(enum stride turn tempo))

;what it senses, all as they are to itself: which way is up, how it goes and
;spins; how far off its way a place near ahead looks and one further on, each
;the sine and the cosine; how far round a stride it is, the same; of each leg
;how far its hip and knee are bent and how fast, and how hard its foot is
;pressed; its last act; and how high the ground is about it
(enums +sense 0
	(erange up 3)
	(erange vel 3)
	(erange spin 3)
	(enum near_sin near_cos later_sin later_cos phase_sin phase_cos)
	(erange hip +robot_legs)
	(erange knee +robot_legs)
	(erange hip_rate +robot_legs)
	(erange knee_rate +robot_legs)
	(erange press +robot_legs)
	(erange acts +act_size)
	(erange ground +feel_places))

;what it keeps. Of this try: how far round a stride it is, how far along the
;pieces, how long it has got no further, how long since it was put there, how
;far off its way it looks. Of its school: the metres it went, how often it
;fell, was stuck and cleared a piece, how its exam went, an +exam, and how long
;that took. And its last act
(enums +keep 0
	(group try (enum phase far stuck age astray))
	(group school (enum metres falls stucks treats exam took))
	(erange acts +act_size))
;an exam is of the first piece it is put on
(enums +exam 0
	(enum none cleared fell stuck))

;a piece of a course: its middle, the way into it and the way out, how much
;higher it is left than come onto, its first solid and how many, and the first
;and the last piece of its course
(enums +tell 0
	(erange at 3)
	(erange into 2)
	(erange out 2)
	(enum rise solid_first solids course_first course_last))

;how a robot is asked what it senses: to look and no more, to be paid for an act
;first, or to start afresh
(enums +how 0
	(enum look pay start))
