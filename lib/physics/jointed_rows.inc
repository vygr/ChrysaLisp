;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the rows of the buffers of ./jointed.shader, where each thing is in them.
; It is imported by that, by the Lisp that fills and reads them, ./jointed.inc
; and ./jointed_gpu.inc, and by an app's own kernels that do, so all have the
; one. The first field of a row is at its start, 0
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the most parts, joints, shapes and pairs of shapes a thing may have, solids a
;Jointed and a crowd may have, and small steps in a step; the most a thing
;meets at once; and the most solids near a thing, and near a part
(defq +jointed_parts_most 48 +jointed_joints_most 48 +jointed_shapes_most 96 +jointed_pairs_most 1024
	+jointed_solids_most 8192 +crowd_solids_most 32768 +jointed_steps_most 256
	+jointed_meets_most 96 +jointed_about_most 64 +jointed_beside_most 8)

;state, a part as it is: where it was as the small step began, how far on it
;is, its turn, w x y z, its velocity and spin, the turn it had, and how hard it
;is pressed on, newtons
(enums +state_row 0
	(erange at 3)
	(erange on 3)
	(erange turn 4)
	(erange vel 3)
	(erange spin 3)
	(erange was 4)
	(enum press))
;middles, where the middle of a thing is in the world
(enums +middle_row 0
	(erange at 3))

;design, how a thing is made: how many parts, joints, shapes of its parts and
;pairs of parts that may meet it has, then all of those. Things not made alike
;each have a design of their own in it, their +ground_row says where
(enums +made_row 0
	(enum parts joints shapes pairs))
;a part: how easily it is moved, 0
;never, and turned about each way of its own, does it fall and stand on the
;solids, 1.0 or 0.0, its first shape and how many, and how far from its middle
;they reach
(enums +part_row 0
	(enum light)
	(erange ease 3)
	(enum stands shape_first shapes reach))
;a joint: its two parts, where it is on each, its axis and the way across that
;to each, how far it goes, and is it a ball, 1.0 or 0.0: of a ball low is how far
;it twists either way, half a turn all the way, and high how far it leans
(enums +joint_row 0
	(enum a b)
	(erange arm_a 3)
	(erange arm_b 3)
	(erange axis_a 3)
	(erange axis_b 3)
	(erange ref_a 3)
	(erange ref_b 3)
	(enum low high ball))
;a shape, a box: its part, its middle and turn to that, half its sizes, how well
;it grips, and how far from its middle a corner is
(enums +shape_row 0
	(enum part)
	(erange at 3)
	(erange turn 4)
	(erange half 3)
	(enum grip reach))
(enums +pair_row 0
	(enum a b))

;aims, what the motor of a joint is told: its angle, or the two a ball joint
;leans by and how far it is twisted, how hard it may turn, 0 limp, how stiff it is and how slowed. With no
;stiffness it is a wheel's: a is how fast it is to turn, radians a second
(enums +aim_row 0
	(enum a b twist most stiff damp))
;solids, what there is to stand on: a box, its middle, half its sizes and its
;turn, and the box square to the world that it is in
(enums +solid_row 0
	(erange at 3)
	(erange half 3)
	(erange turn 4)
	(erange low 3)
	(erange high 3))
;grounds, which of the solids a thing is among, and where in design its own is
(enums +ground_row 0
	(enum first many design))

;a box that is looked at for what it meets
(enums +box_row 0
	(erange at 3)
	(erange turn 4)
	(erange half 3))
;a meet: its part, the other, -1 for a solid, and which solid; the way out of
;the other; the place on each, in their own spaces, the other's where it took
;its grip; the grip, how hard it has been pressed, and how hard it is in this
;small step
(enums +meet_row 0
	(enum part other solid)
	(erange way 3)
	(erange on 3)
	(erange held 3)
	(enum grip press now))
;the room to work in: the two boxes, and whose they are
(enums +work_row 0
	(erange one +box_row_size)
	(erange two +box_row_size)
	(enum part other solid grip)
	(erange spare 8))
;meets, what a thing meets: its two banks of them, one as it was and one to be,
;the room to work in, and how hard the motor of each wheel is turning it, by its
;joint, that is kept
(defq +meets_bank (* +jointed_meets_most +meet_row_size))
(enums +meets_row 0
	(erange banks (* 2 +meets_bank))
	(erange work +work_row_size)
	(erange motor +jointed_joints_most))

;the solids near a thing, and those near a part, how many and which
(enums +about_row 0
	(enum many)
	(erange which +jointed_about_most))
(enums +beside_row 0
	(enum many)
	(erange which +jointed_beside_most))
;near: which of the banks of meets is the one that is, how many each has, a word
;to work in, the key of each meet, and the solids near the thing; then, for each
;of its parts, a +beside_row
(enums +near_row 0
	(enum bank)
	(erange many 2)
	(enum word)
	(erange keys (* 2 +jointed_meets_most))
	(erange about +about_row_size))
