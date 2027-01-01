;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the names that Robots' kernels and its Lisp share: what a robot is made of,
; what it senses, does and keeps, how a piece of its course is told to it, and
; what it is asked. ./robot_sense.shader, ./robot_drive.shader,
; ./robot_squad.shader, ./mind.inc, ./school.inc, ./crew.inc and ./course.inc import it. The rows of its body
; are lib/physics/jointed_rows.inc's, of its learning lib/nn/rl_rows.inc's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how long a square of a course is, metres; how many legs a robot may have; how
;far each number of an act may go; how many places it feels the ground at, across and
;along; how high over the course's line it is put, clear of a floor that is over
;that, as the top of a climb down is; how many a squad may be; how many lanes a course has, how far apart, metres,
;and how far to a side one has to be to go over a bridge and not under it; and how much more room than it is tall
;one is to have to go under
(defq +piece_metres 8.0 +legs_most 6 +act_most 1.5
	+feel_across 3 +feel_along 7 +feel_places (* +feel_across +feel_along)
	+put_up 0.05d +squad_most 24
	+lanes_many 7 +lane_apart 0.8 +lane_over 2.0 +head_room 0.2f
	;a charge pack: how much of what one can take it gives back; how hurt one is to be
	;to take it, 0 to 1; how near it is to come, over the ground, metres; and of how many
	;pieces, from the one it is on, it is told which have one now
	+pack_mends 0.5 +pack_hurt 0.08d +pack_near 1.1 +packs_told 3)

;the parts of a robot, its body and then those of each leg, and the joints of
;each leg, as ./crew.inc makes them
(enums +leg_part 0
	(enum upper lower foot))
(enums +leg_joint 0
	(enum ankle hip knee))
(enums +robot_part 0
	(enum body)
	(erange legs (* +legs_most +leg_part_size)))
(enums +robot_joint 0
	(erange legs (* +legs_most +leg_joint_size)))
;a kind of robot, ./crew.inc's: how many legs it has; how high its body is as it
;stands straight; how long the two parts of a leg are, hip to knee and knee to
;ankle, how far a leg may reach and how near, how high over the ground its top is, and what a foot's press is times,
;to be about 1 at most, how far it reaches to a side and ahead, and how fast its
;trot is, metres a second; how upright, 1 all of it, or it has fallen; its motors, a leg's and a foot's, how hard, how stiff and
;how slowed; how it goes, how high a hip is over its ankle, how high and how far
;a step is, strides a second, how much further and higher an act may put a foot,
;and how fast its wheels turn, 0 for feet; where in a stride each leg is; and
;where each of its parts is as it stands
(enums +plan 0
	(enum legs up upper lower leg_far leg_near press_part tall wide long quick upright)
	(enum leg_most leg_stiff leg_damp foot_most foot_stiff foot_damp)
	(enum stand_high step_high step_far strides foot_on foot_up roll)
	(erange phase +legs_most)
	(erange stand (* 3 +robot_part_size)))
;what is stepped as one: a robot, and the parts of the mate that is nearest it,
;as that has them
(enums +thing_part 0
	(erange own +robot_part_size)
	(erange mate +robot_part_size))
;what it senses of its mates, all to its side and ahead of it, 0 all of it for
;none: the nearest, how near, 1 to 0, where, and how fast it goes over how fast
;it does itself; then what a flock steers by, as (. physics :flock) has it, of
;those near: how many, 1 for all, where their middle is, how fast they go, the
;same, and the way out from those that are too near
(enums +mates 0
	(enum near side ahead side_vel ahead_vel)
	(enum many mid_side mid_ahead mid_side_vel mid_ahead_vel push_side push_ahead))

;an act, what is added to its trot: how far on and how high each foot is, of one on
;two feet how far each ankle leans, where the third and fourth foot's on would be, how
;long a stride is, how hard it turns, and how quick a stride is
(enums +act 0
	(erange on +legs_most)
	(erange up +legs_most)
	(enum stride turn tempo))

;what it senses, all as they are to itself: which way is up, how it goes and
;spins; how far off its way a place near ahead looks and one further on, each
;the sine and the cosine; how far round a stride it is, the same; of each leg
;how far its hip and knee are bent and how fast, and how hard its foot is
;pressed; its last act; how high the ground is about it; its mates, a +mates; and
;what it is asked for and what it carries, an +order's pace and load; and how hurt it
;is, 0 to 1, and of the next charge pack there is, how near, 1 to 0, 0 for none, and
;where, to its side and ahead. What is new comes last: a net that had learnt
;before it was is widened by it, (net-widen) of ./mind.inc
(enums +sense 0
	(erange up 3)
	(erange vel 3)
	(erange spin 3)
	(enum near_sin near_cos later_sin later_cos phase_sin phase_cos)
	(erange hip +legs_most)
	(erange knee +legs_most)
	(erange hip_rate +legs_most)
	(erange knee_rate +legs_most)
	(erange press +legs_most)
	(erange acts +act_size)
	(erange ground +feel_places)
	(erange mates +mates_size)
	(enum pace load)
	(enum hurt pack_near pack_side pack_ahead))

;what it may be asked for less than all it can: to hold, to go slower, to back
(enums +ask 0
	(enum hold slow back))

;what it keeps. Of this try: how far round a stride it is, how far along the
;pieces, how long it has got no further, how long since it was put there, how
;far off its way it looks, and is it solid to its mates, 1 once it has been clear
;of them all; how far to the side of the middle of its course it is, how far to
;the side it is to go, and how fast it gets on, metres a second; and how far it tips the way it
;looks, radians, how fast, and how fast it goes that way, and, of one on two legs, how far up
;ahead the ground under each slopes, radians; and how hurt it is, 0 to 1, and the
;piece, 1 for the first, whose pack it has had. What it is asked for: its pace, 1 as fast as it can along its
;course, less that much of its trot's, 0 to hold where it is and face a way,
;radians, below 0 to back; and what it carries, that much of its body's weight. Of its squad: is a mate in its way now, how far along the one it
;may join is, -1 for none, which it is given to meet, -1 for none, and what it
;senses of them, and how much each lane is taken by those it would come up with. Of its school: the metres it went, how often it
;fell, was stuck and cleared a piece, how its exam went, an +exam, how long
;that took and the piece it ended on, and of each +ask how many acts it was asked for it, and how well it
;did as asked in them, 1 each at best; how many charge packs it had, and how many it
;went by that it was hurt enough for. And its last act
(enums +keep 0
	(group try (enum phase far stuck age astray solid beside lane rate tip tip_by along) (erange slope 2) (enum hurt had))
	(group order (enum pace face load))
	(group squad (enum crowded join mate) (erange seen +mates_size) (erange taken +lanes_many))
	(group school (enum metres falls stucks treats exam took sat) (erange asked +ask_size) (erange obeyed +ask_size) (enum charges missed))
	(erange acts +act_size))
;an exam is of the first piece it is put on
(enums +exam 0
	(enum none cleared fell stuck))
;and is one sat, with no chance in it: by each alone, or by all of a squad at once,
;half of them the other way
(enums +sit 0
	(enum none alone among))

;a piece of a course: its middle, the way into it and the way out, how much
;higher it is left than come onto, how far to the side its middle goes, there and
;back, and how much room there is under what is over that; its first solid and how
;many, and the first and the last piece of its course; and where its charge pack is,
;and is it there, 1 or 0
(enums +tell 0
	(erange at 3)
	(erange into 2)
	(erange out 2)
	(enum rise bend head solid_first solids course_first course_last)
	(erange pack 3)
	(enum there))

;how a robot is asked what it senses: to look and no more, to be paid for an act
;first, or to start afresh
(enums +how 0
	(enum look pay start))

;which of the chances of a robot at a step is which
(enums +chance 1
	(enum shove shove_x shove_z piece side turn phase join joins ask asks ask_pace ask_face load loads turns hurt hurts knock knocks))
