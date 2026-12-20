;how many numbers an instance is, (wreck-inst), and a thing's record, by
;its number. Shared by lib/wreck/ and its natives, lib/wreck/lisp.vp
;each thing that moves looked at, is it far, every so many steps
(defq +leaf_inst 20 +far_every 8)

;a thing's record, by its number: its rung, a mass whole 6, a storey
;whole 7, a patch whole 8, a section 3 of its walls and 4 of its floors,
;a leaf 5; its node of the tree its slot, a section's (name slots d lo hi
;leaves), a leaf's (name at d lo hi key), at its place among its mass's,
;a whole's (name :nil 0 lo hi d j ps), d its mass's details, (wreck-tree),
;ps its sections; the mass it is of and its cell there, a storey's or a
;patch's its storey; the building's hash; its size and kind; still, moving,
;shaking or gone; how it has moved, its track below, :nil if it never
;has; its places among the rubble's buffers as it lies still there, and
;which batch it lies in, :storey standing, :tree come to rest; when it
;last began to move; its leaves as they stood, (wreck-groups), and the
;middle it was about there
(enums +rec 0
	(enum rung slot mass cell id dims kind state track rubble batch moved groups origin))
;its track, a doubles: its velocity a step before, how long it has been
;at rest, 1 if it was tipped off what held it and has not fallen since,
;else 0, and the ground's height as it was last asked, and where, x z
(enums +track 0
	(enum vx vy vz rest tipped high hx hz))

;what (wreck-move) wants done: nothing more; the ground's height under
;a thing; one far from the walker looked at; one fallen out of the world
(enums +want 0
	(enum none high look lost))

;its state, a nums: where in what moves it is, 1 if what it stopped at
;was looked at and is kept, and how many crashes it heard; and its
;numbers, a doubles, (wreck-move-nums)
(enums +move 0
	(enum at stage crashes))
(enums +mk 0
	;of the step
	(enum dt air keep keep_turn lost now far_x far_z far steep)
	;the tuning of wreck.inc, each its constant there
	(enum crash_jolt break_piece break_section settle_speed rest_for rest_speed rest_lean rest_rock
		flat_near topple_thick topple_cos prop_cos topple_rate topple_most prop_rate prop_most tidy_section half one nought)
	;kept over a stop
	(enum speed jolt))

