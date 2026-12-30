;how many numbers an instance is, (wreck-inst), and a thing's record, by
;its number. Shared by lib/wreck/ and its natives, lib/wreck/lisp.vp
;an instance of a shape, (wreck-inst), so many numbers: where its corner
;is, its building's number, its turn, a quaternion, x y z w, as
;lib/math/place.inc has it, its size, its kind, where it starts on each
;axis, the faces it hides, and its own start of each mark, its bay and
;storey
(enums +inst 0
	(group at
		(enum x y z))
	(enum id)
	(group turn
		(enum qx qy qz qw))
	(group dims
		(enum sx sy sz))
	(enum kind)
	(group start
		(enum ux uy uz))
	(enum hide u0 v0 ci cj))
;each thing that moves looked at, is it far, every so many steps
(defq +far_every 8)

;a thing's record, by its number: its rung, +rung below; its node of the
;tree its slot, a section's (name slots d lo hi leaves), a leaf's (name
;at d lo hi key), at its place among its mass's, a whole's (name :nil 0
;lo hi d j ps), d its mass's details, (wreck-tree), ps its sections; the
;mass it is of and its cell there, a storey's or a patch's its storey;
;the building's hash; its size and kind; still, moving, shaking or gone;
;how it has moved, its track below, :nil if it never has; its places
;among the rubble's buffers as it lies still there, and which batch it
;lies in, :storey standing, :tree come to rest; when it last began to
;move; its leaves as they stood, (wreck-groups), and the middle it was
;about there; and if its box is not square to the building, a sloped
;panel's, how that lay as it stood, (middle turn), (wreck-fit), its
;leaves then as they are in its box, about 0, else :nil
(enums +rec 0
	(enum rung slot mass cell id dims kind state track rubble batch moved groups origin lay))
;its track, a doubles: its velocity a step before, how long it has been
;at rest, 1 if it was tipped off what held it and has not fallen since,
;else 0, and the ground's height as it was last asked, and where, x z
(enums +track 0
	(enum vx vy vz rest tipped high hx hz))

;what (wreck-move) wants done: nothing more; the ground's height under
;a thing; one far from the walker looked at; one fallen out of the world
(enums +want 0
	(enum none high look lost))

;a thing's leaves of one shape, a group, (wreck-groups), their key,
;instances and the cell they are carried in each frame, a carried, its
;key and its instances, (wreck-carry)
(enums +group 0
	(enum key insts cell))
;the world of another wreck one stands in, (:stand_in): that, the number
;its walls there are named from, where its frame is, held by all of them,
;and how it is turned, a spin held, their type, is a mass whole one, is it
;moved, and the thing there it is the walls of, :nil none
(enums +stands 0
	(enum world key at spin type whole moves of))
(enums +carried 0
	(enum key insts))
;what was blasted to dust, for the app to show, (:dusted): the middle it
;had, how big, how fast it went, is it leaves, its box if a whole thing
;went at once, (dims turn), else :nil, and is it a window's glass
(enums +dusted 0
	(enum at big vel leafy box glass))

;a thing's rung, what of a building it is, by its groups, (within): all
;the library's, built; the small, a leaf and the sections, a section of
;its walls and of its floors; the wholes, a mass, and what one opens
;into, a storey of it and a patch of a storey; an app's own rungs from
;+rung_size, (:break_own)
(enums +rung 0
	(group built
		(group small
			(enum leaf)
			(group section
				(enum wall floor)))
		(group whole
			(enum mass)
			(group opened
				(enum storey patch)))))

;its state, a nums: where in what moves it is, 1 if what it stopped at
;was looked at and is kept, and how many crashes it heard; and its
;numbers, a doubles, (wreck-move-nums)
(enums +move 0
	(enum at stage crashes))
(enums +mk 0
	;of the step
	(enum dt air keep keep_turn lost now far_x far_z far steep)
	;the tuning of wreck.inc, each its constant there
	(group tuned
		(enum crash_jolt break_piece break_section settle_speed rest_for rest_speed rest_lean rest_rock
			flat_near topple_thick topple_cos prop_cos topple_rate topple_most prop_rate prop_most))
	(enum tidy_section half one nought)
	;kept over a stop
	(enum speed jolt))

