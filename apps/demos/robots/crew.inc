;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the crew: the kinds of robot there are, each a body on legs of two parts, a
; motor at every hip and knee, and at the end of each a foot on a ball joint or
; a wheel. A kind is a +frame, no more than numbers: how many legs and where,
; how long, how heavy, what each part meets the world by, how strong its motors
; are and how it trots. Its parts are lib/physics/jointed.inc's, and what is
; drawn of it is ./droid.inc's.
;
; What it does with them is its mind's, ./mind.inc, and its kernels have it as
; a +plan, (crew-plan). A new kind is one more of +crew_frames.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed.inc")
(import "./rows.inc")

;the kinds: the worker, on four legs; one on stilts, tall and light; the crab,
;low and wide on six; the bruiser, heavy and strong; the roller, on wheels;
;the tracker, six of those in two rows, a track round each; the hound, light, low
;and long on four quick legs; the launcher, on tracks, with room for two boxes of
;missiles; the buggy, on six fat wheels; the half track,
;wheels before and tracks behind; the trike, light, on four wheels, a diamond; and
;the brawler, heavy, on two legs, after Armour's
(enums +crew 0
	(enum worker stilts crab bruiser roller tracker hound launcher buggy half trike brawler))
;a kind: its name, its legs, left and right in turn from the back, (across along
;phase), one in the middle at 0 across, the phase where in a stride each is; how high the middles of its body,
;an upper part, a lower part and a foot are as it stands straight, how high an
;ankle is and how long the two parts of a leg are; what each of those parts
;weighs, kilograms; the boxes each meets the world by, ((at half [turn]) ...),
;turned about the way across, and how well each part of it grips, soles, tyres and tracks
;as rubber does, more than what is on them weighs; its motors, a
;leg's and a foot's, (most stiff damp); and how it goes, (stand_high step_high
;step_far strides foot_on foot_up roll): how high its hips are over its ankles,
;how high and far a step is, how many a second, how much of each its act may
;add, and how fast its wheels turn, radians a second, 0 for feet
(enums +frame 0
	(enum name legs highs lengths weights boxes grips leg_motor foot_motor gait))
;a robot in a world: its body, its legs' upper and lower parts and its feet, and
;its hips, knees and ankles, or axles, each in the order of its legs
(enums +robot 0
	(enum body uppers lowers feet hips knees ankles))

(defq +crew_frames ''(
	("worker" ((-0.26 -0.32 0.0) (0.26 -0.32 0.5) (-0.26 0.32 0.5) (0.26 0.32 0.0)) (0.635 0.46 0.16 0.02) (0.055 0.28 0.255) (12.0 1.2 0.6 0.35)
		;its hull, the frame under it, the drum on its back, its head, its jaw and
		;the bearings of its hips, before and behind. Its aerial bends, and meets
		;nothing
		((((0.0 -0.005 -0.01) (0.17 0.1 0.41)) ((0.0 -0.115 -0.01) (0.11 0.02 0.35)) ((0.0 0.155 -0.24) (0.15 0.08 0.08)) ((0.0 0.085 0.58) (0.12 0.12 0.13))
			((0.0 -0.05 0.59) (0.08 0.035 0.12)) ((0.0 -0.04 0.3) (0.195 0.05 0.07)) ((0.0 -0.04 -0.3) (0.195 0.05 0.07)))
			(((0.0 0.0 -0.01) (0.048 0.17 0.065))) (((0.0 0.0 0.0) (0.034 0.115 0.05))) (((0.0 0.0 0.0) (0.048 0.02 0.048))))
		(0.3 0.3 0.3 1.0) (70.0 500.0 8.0) (8.0 20.0 0.3) (0.435 0.12 0.1 3.5 0.12 0.14 0.0))
	("stilts" ((-0.25 -0.34 0.0) (0.25 -0.34 0.5) (-0.25 0.34 0.5) (0.25 0.34 0.0)) (0.9 0.665 0.255 0.02) (0.055 0.42 0.4) (6.0 0.8 0.5 0.3)
		;a narrow hull, the tanks along it, what its legs turn on, before and
		;behind, a neck and a head up on it
		((((0.0 0.0 0.0) (0.1 0.09 0.37)) ((0.0 0.02 0.0) (0.16 0.045 0.2)) ((0.0 -0.025 -0.34) (0.25 0.05 0.05)) ((0.0 -0.025 0.34) (0.25 0.05 0.05))
			((0.0 0.16 0.27) (0.04 0.1 0.04)) ((0.0 0.26 0.33) (0.08 0.07 0.13)))
			(((0.0 0.0 0.0) (0.032 0.21 0.04))) (((0.0 0.0 0.0) (0.026 0.19 0.032))) (((0.0 0.0 0.0) (0.048 0.02 0.048))))
		(0.3 0.3 0.3 1.0) (70.0 500.0 8.0) (6.0 15.0 0.25) (0.66 0.13 0.09 3.2 0.18 0.24 0.0))
	("crab" ((-0.36 -0.36 0.0) (0.36 -0.36 0.5) (-0.4 0.0 0.5) (0.4 0.0 0.0) (-0.36 0.36 0.0) (0.36 0.36 0.5)) (0.47 0.355 0.155 0.02) (0.055 0.2 0.2) (10.0 0.7 0.4 0.25)
		;a flat hull, a shell on it, what its legs turn on, and its eyes before
		((((0.0 0.0 0.0) (0.23 0.07 0.39)) ((0.0 0.09 -0.02) (0.19 0.05 0.34)) ((0.0 -0.015 -0.36) (0.36 0.05 0.055)) ((0.0 -0.015 0.0) (0.4 0.05 0.055))
			((0.0 -0.015 0.36) (0.36 0.05 0.055)) ((0.0 0.05 0.44) (0.13 0.08 0.06)))
			(((0.0 0.0 0.0) (0.036 0.11 0.045))) (((0.0 0.0 0.0) (0.028 0.09 0.036))) (((0.0 0.0 0.0) (0.046 0.02 0.046))))
		(0.3 0.3 0.3 1.0) (50.0 400.0 6.0) (5.0 12.0 0.2) (0.3 0.09 0.07 4.0 0.1 0.12 0.0))
	("bruiser" ((-0.42 -0.34 0.0) (0.42 -0.34 0.5) (-0.42 0.34 0.5) (0.42 0.34 0.0)) (0.68 0.44 0.19 0.028) (0.07 0.26 0.24) (45.0 3.5 2.2 1.2)
		;a deep hull, shoulders over its front legs, a small head between them, its
		;haunches, what its legs turn on, and its two stacks
		((((0.0 0.02 -0.04) (0.26 0.19 0.4)) ((0.0 0.15 0.28) (0.44 0.12 0.18)) ((0.0 0.12 0.54) (0.1 0.09 0.1)) ((0.0 -0.02 -0.34) (0.33 0.09 0.1))
			((0.0 -0.11 -0.34) (0.42 0.08 0.08)) ((0.0 -0.11 0.34) (0.42 0.08 0.08)) ((0.0 0.28 -0.26) (0.21 0.1 0.04)))
			(((0.0 0.0 0.0) (0.075 0.15 0.1))) (((0.0 0.0 0.0) (0.062 0.11 0.08))) (((0.0 0.0 0.0) (0.08 0.028 0.08))))
		(0.3 0.3 0.3 1.0) (260.0 1900.0 28.0) (28.0 70.0 1.0) (0.41 0.1 0.12 3.0 0.12 0.14 0.0))
	("roller" ((-0.31 -0.22 0.0) (0.31 -0.22 0.5) (-0.31 0.22 0.5) (0.31 0.22 0.0)) (0.56 0.43 0.24 0.13) (0.13 0.2 0.2) (14.0 1.0 0.7 1.0)
		;a hull like a boat, a pod on it with its eye, the bar over it, what its legs
		;turn on, and wheels of three boxes, as good as round
		((((0.0 0.02 0.0) (0.17 0.08 0.34)) ((0.0 0.17 0.15) (0.1 0.07 0.13)) ((0.0 0.17 -0.14) (0.14 0.09 0.13))
			((0.0 -0.03 -0.22) (0.31 0.05 0.05)) ((0.0 -0.03 0.22) (0.31 0.05 0.05)))
			(((0.0 0.0 0.0) (0.04 0.1 0.05))) (((0.0 0.02 0.0) (0.03 0.09 0.04)))
			(((0.0 0.0 0.0) (0.035 0.092 0.092) 0.0) ((0.0 0.0 0.0) (0.035 0.092 0.092) 0.5236) ((0.0 0.0 0.0) (0.035 0.092 0.092) 1.0472)))
		(0.3 0.3 0.3 1.3) (90.0 700.0 10.0) (8.0 0.0 0.0) (0.32 0.0 0.0 3.0 0.12 0.16 14.0))
	("tracker" ((-0.31 -0.36 0.0) (0.31 -0.36 0.5) (-0.31 0.07 0.5) (0.31 0.07 0.0) (-0.31 0.36 0.0) (0.31 0.36 0.5)) (0.49 0.375 0.21 0.13) (0.13 0.16 0.16) (22.0 0.8 0.6 1.0)
		;a hull between its tracks, a deck, a gun on it, an eye on a mast at its side, and
		;what its legs turn on. Each wheel may have all there is of its side's motor,
		;as a track gives it to those that bear, and the middle ones are before its
		;weight, so the front ones may be lifted on to a step. The legs are forks, about its tracks, their upper parts
		;met no lower than what is over the wheels, that they swing by
		((((0.0 0.0 0.0) (0.19 0.085 0.41)) ((0.0 0.115 -0.12) (0.15 0.04 0.21)) ((0.05 0.22 -0.11) (0.11 0.07 0.13)) ((-0.155 0.24 0.2) (0.03 0.15 0.03))
			((-0.155 0.42 0.21) (0.09 0.05 0.08)) ((0.0 -0.04 -0.36) (0.31 0.045 0.045)) ((0.0 -0.04 0.07) (0.31 0.045 0.045)) ((0.0 -0.04 0.36) (0.31 0.045 0.045)))
			(((0.0 0.045 0.0) (0.092 0.035 0.045))) (((0.0 0.0 0.0) (0.076 0.1 0.03)))
			(((0.0 0.0 0.0) (0.05 0.092 0.092) 0.0) ((0.0 0.0 0.0) (0.05 0.092 0.092) 0.5236) ((0.0 0.0 0.0) (0.05 0.092 0.092) 1.0472)))
		(0.3 0.3 0.3 1.3) (160.0 1200.0 18.0) (36.0 0.0 0.0) (0.26 0.0 0.0 3.0 0.09 0.13 14.0))
	("hound" ((-0.26 -0.34 0.0) (0.26 -0.34 0.5) (-0.26 0.34 0.5) (0.26 0.34 0.0)) (0.59 0.445 0.185 0.02) (0.055 0.26 0.26) (10.0 0.7 0.4 0.3)
		;a waist, a deep chest, a head out before it, the saddle its guns are on, and
		;what its legs turn on. They are soft for how light it is: stiffer, they throw
		;it off its feet
		((((0.0 0.005 -0.17) (0.08 0.06 0.23)) ((0.0 -0.005 0.21) (0.105 0.095 0.17)) ((0.0 0.095 0.51) (0.06 0.055 0.12)) ((0.0 0.095 -0.02) (0.215 0.012 0.07))
			((0.0 -0.015 -0.34) (0.26 0.045 0.045)) ((0.0 -0.015 0.34) (0.26 0.045 0.045)))
			(((0.0 0.0 0.0) (0.034 0.13 0.05))) (((0.0 0.0 0.0) (0.026 0.115 0.036))) (((0.0 0.0 0.0) (0.048 0.02 0.048))))
		(0.3 0.3 0.3 1.0) (50.0 360.0 5.5) (8.0 20.0 0.3) (0.41 0.09 0.09 4.4 0.16 0.2 0.0))
	("launcher" ((-0.31 -0.36 0.0) (0.31 -0.36 0.5) (-0.31 0.07 0.5) (0.31 0.07 0.0) (-0.31 0.36 0.0) (0.31 0.36 0.5)) (0.49 0.375 0.21 0.13) (0.13 0.16 0.16) (27.0 0.8 0.6 1.0)
		;the tracker's legs under a hull as low, a deck out over its tracks, two boxes
		;of missiles side by side on that, and its eye before them
		((((0.0 0.0 0.0) (0.19 0.085 0.42)) ((0.0 0.115 -0.14) (0.3 0.02 0.29)) ((0.0 0.105 0.0) (0.38 0.01 0.42)) ((0.0 0.23 -0.1) (0.26 0.07 0.12)) ((0.0 0.15 0.32) (0.09 0.05 0.09))
			((0.0 -0.04 -0.36) (0.31 0.045 0.045)) ((0.0 -0.04 0.07) (0.31 0.045 0.045)) ((0.0 -0.04 0.36) (0.31 0.045 0.045)))
			(((0.0 0.045 0.0) (0.092 0.035 0.045))) (((0.0 0.0 0.0) (0.076 0.1 0.03)))
			(((0.0 0.0 0.0) (0.05 0.092 0.092) 0.0) ((0.0 0.0 0.0) (0.05 0.092 0.092) 0.5236) ((0.0 0.0 0.0) (0.05 0.092 0.092) 1.0472)))
		(0.3 0.3 0.3 1.3) (180.0 1400.0 20.0) (40.0 0.0 0.0) (0.26 0.0 0.0 3.0 0.09 0.13 14.0))
	("buggy" ((-0.36 -0.4 0.0) (0.36 -0.4 0.5) (-0.36 0.0 0.5) (0.36 0.0 0.0) (-0.36 0.4 0.0) (0.36 0.4 0.5)) (0.52 0.405 0.24 0.16) (0.16 0.16 0.16) (18.0 0.8 0.6 1.6)
		;a hull that is up at its nose, its engine, its eye, the cage over them, and what its
		;legs turn on; each of six fat wheels on a leg of its own
		((((0.0 0.0 0.0) (0.18 0.07 0.4)) ((0.0 0.1 -0.27) (0.13 0.05 0.12)) ((0.0 0.12 0.21) (0.08 0.05 0.09)) ((0.0 0.255 -0.055) (0.13 0.02 0.135)) ((0.0 0.15 0.13) (0.15 0.1 0.03))
			((0.0 -0.035 -0.4) (0.36 0.045 0.045)) ((0.0 -0.035 0.0) (0.36 0.045 0.045)) ((0.0 -0.035 0.4) (0.36 0.045 0.045)))
			(((0.0 0.045 0.0) (0.114 0.035 0.045))) (((0.0 0.0 0.0) (0.096 0.1 0.03)))
			(((0.0 0.0 0.0) (0.074 0.113 0.113) 0.0) ((0.0 0.0 0.0) (0.074 0.113 0.113) 0.5236) ((0.0 0.0 0.0) (0.074 0.113 0.113) 1.0472)))
		(0.3 0.3 0.3 1.3) (130.0 900.0 14.0) (14.0 0.0 0.0) (0.26 0.0 0.0 3.0 0.15 0.19 14.0))
	("half track" ((-0.31 -0.38 0.0) (0.31 -0.38 0.5) (-0.31 0.01 0.5) (0.31 0.01 0.0) (-0.31 0.44 0.0) (0.31 0.44 0.5)) (0.49 0.375 0.21 0.13) (0.13 0.16 0.16) (20.0 0.8 0.6 1.0)
		;a bonnet, a cab, a bed behind that, its eye on the bonnet, a stand for its gun, and what its legs turn
		;on: the tracker's, the first two with a tyre each and no track
		((((0.0 0.0 -0.02) (0.17 0.075 0.46)) ((0.0 0.105 0.32) (0.13 0.04 0.13)) ((0.0 0.17 0.09) (0.19 0.1 0.1)) ((0.0 0.105 -0.24) (0.25 0.025 0.22)) ((0.0 0.19 0.32) (0.08 0.05 0.08)) ((0.0 0.17 -0.23) (0.09 0.06 0.09))
			((0.0 -0.04 -0.38) (0.31 0.045 0.045)) ((0.0 -0.04 0.01) (0.31 0.045 0.045)) ((0.0 -0.04 0.44) (0.31 0.045 0.045)))
			(((0.0 0.045 0.0) (0.092 0.035 0.045))) (((0.0 0.0 0.0) (0.076 0.1 0.03)))
			(((0.0 0.0 0.0) (0.05 0.092 0.092) 0.0) ((0.0 0.0 0.0) (0.05 0.092 0.092) 0.5236) ((0.0 0.0 0.0) (0.05 0.092 0.092) 1.0472)))
		(0.3 0.3 0.3 1.3) (160.0 1200.0 18.0) (30.0 0.0 0.0) (0.26 0.0 0.0 3.0 0.09 0.13 14.0))
	("trike" ((0.0 -0.46 0.0) (-0.38 0.0 0.5) (0.38 0.0 0.5) (0.0 0.46 0.0)) (0.505 0.41 0.25 0.17) (0.17 0.16 0.16) (9.5 0.8 0.6 1.3)
		;a hull and its nose, its eye on that, an arm each side of the wheel behind and
		;of that before, and what the two in the middle turn on. Its wheels are a
		;diamond: the two bear the most and turn it, and the others are dragged round
		;and keep it from tipping, up a bank or down
		((((0.0 0.0 -0.03) (0.13 0.075 0.24)) ((0.0 -0.01 0.28) (0.08 0.04 0.09)) ((0.0 0.135 0.255) (0.08 0.05 0.09))
			((-0.125 -0.015 -0.37) (0.018 0.028 0.14)) ((0.125 -0.015 -0.37) (0.018 0.028 0.14))
			((-0.125 -0.015 0.37) (0.018 0.028 0.14)) ((0.125 -0.015 0.37) (0.018 0.028 0.14)) ((0.0 -0.015 0.0) (0.38 0.045 0.045)))
			(((0.0 0.045 0.0) (0.092 0.035 0.045))) (((0.0 0.0 0.0) (0.076 0.1 0.03)))
			(((0.0 0.0 0.0) (0.055 0.12 0.12) 0.0) ((0.0 0.0 0.0) (0.055 0.12 0.12) 0.5236) ((0.0 0.0 0.0) (0.055 0.12 0.12) 1.0472)))
		(0.3 0.3 0.3 1.3) (140.0 1000.0 14.0) (24.0 0.0 0.0) (0.27 0.0 0.0 3.0 0.13 0.16 13.0))
	("brawler" ((-0.17 0.0 0.0) (0.17 0.0 0.5)) (1.066 0.663 0.273 0.0325) (0.078 0.39 0.39) (36.0 4.0 2.3 2.4)
		;a deep hull hunched over its legs, its head low before that, a stack each side
		;behind, and its arms. Its feet are as broad as there is room for, so its middle
		;is over the edge of the one it stands on, and its ankles stiff, that keep it
		;up, robot_drive.shader
		((((0.0 0.052 0.0) (0.221 0.169 0.325)) ((0.0 -0.2275 0.0) (0.143 0.0845 0.182)) ((0.0 0.0 0.416) (0.13 0.104 0.13)) ((0.0 0.234 -0.26) (0.169 0.117 0.065))
			((0.0 0.065 0.09) (0.39 0.08 0.17)))
			(((0.0 0.0 0.0) (0.0754 0.221 0.091))) (((0.0 0.0 0.0) (0.06 0.195 0.08))) (((0.0 0.0 0.0325) (0.1625 0.0325 0.234))))
		(0.3 0.3 0.3 0.8) (630.0 4300.0 63.0) (130.0 1300.0 26.0) (0.688 0.052 0.114 1.68 0.13 0.2 0.0))))

;module
(env-push)

(defun doubles-of (vals)
	; (doubles-of (num ...)) -> doubles
	(apply (const doubles) (map (const n2d) vals)))

(defq ;how far down a part that is not there is
	+robot_gone (n2d -100)
	;how a limp leg drags, and a limp foot
	+hip_drag (n2d 0.3) +foot_drag (n2d 0.3)
	;how far a leg goes, and an ankle leans, radians
	+hip_far (n2d 1.6) +knee_far (n2d 2.4) +ankle_far (n2d 1.3)
	;and how far one twists that has a long foot, on two legs: a round one may go
	;round and round and it is all the same
	+ankle_twist (n2d 0.35)
	;how near straight a leg may be, and how far folded, of how long it is; and
	;the weight a foot's press is as much to feel of
	+leg_reach (n2d 0.989) +leg_fold (n2d 0.225) +press_weight (n2d 0.206)
	;how much of a robot is behind a limb of it, that gives way at its joints,
	;as another meets it: what has the light push the heavy, and two alike each
	;other, about as far as when both are in the one world
	+limb_part (n2d 0.3))

(defun crew-shapes (frame)
	; (crew-shapes frame) -> (body upper lower foot)
	;what each part meets the world by, as (. jointed :shapes) has it
	(map (lambda (boxes grip)
			(map (lambda ((at half &optional turn))
				(list (doubles-of at) (doubles-of half) (if turn (quat-axis-angle (doubles +double_1 +double_0 +double_0) (n2d turn))) (n2d grip))) boxes))
		(elem-get frame +frame_boxes) (elem-get frame +frame_grips)))

(defun part-shapes (frame)
	; (part-shapes frame) -> (shapes ...)
	;of each +robot_part in turn, none for those of legs it has not got
	(bind '(body &rest leg) (crew-shapes frame))
	(defq out (cat (list body) (apply (const cat) (map (lambda (&ignore) leg) (elem-get frame +frame_legs)))))
	(times (- +robot_part_size (length out)) (push out (list)))
	out)

(defun gone-part (world)
	; (gone-part world) -> id
	;one that meets nothing, far under it all, that nothing moves
	(defq part (. world :part (doubles +double_0 +robot_gone +double_0) (doubles +double_1 +double_1 +double_1) +double_0))
	(. world :shapes part (list))
	part)
;module

(defun crew-legs (kind)
	; (crew-legs kind) -> count
	(length (elem-get (elem-get +crew_frames kind) +frame_legs)))

(defun crew-upright (kind)
	; (crew-upright kind) -> double
	;how upright it is, 1 all of it, or it has fallen: one on two legs that lies on
	;its nose is not on its feet, and shuffles on so if it is let
	(if (= (crew-legs kind) 2) (const (n2d 0.7)) (const (n2d 0.35))))

(defun crew-weight (kind)
	; (crew-weight kind) -> kilograms
	(bind '(body &rest leg) (elem-get (elem-get +crew_frames kind) +frame_weights))
	(+ (n2d body) (* (n2d (crew-legs kind)) (nums-sum (doubles-of leg)))))

(defun robot-make (world kind at turn)
	; (robot-make world kind at turn) -> robot
	;one of the crew in a Jointed, its feet at a place, turned, its legs straight
	(defq frame (elem-get +crew_frames kind) put (lambda (x y z) (nums-add at (quat-vec3-rot turn (doubles x y z))))
		across (quat-vec3-rot turn (doubles +double_1 +double_0 +double_0)) up (quat-vec3-rot turn (doubles +double_0 +double_1 +double_0))
		wheels (/= (n2d (last (elem-get frame +frame_gait))) +double_0))
	(bind '(body_high upper_high lower_high foot_high) (doubles-of (elem-get frame +frame_highs)))
	(bind '(ankle_high upper_long lower_long) (doubles-of (elem-get frame +frame_lengths)))
	(bind '(body_weight upper_weight lower_weight foot_weight) (doubles-of (elem-get frame +frame_weights)))
	(bind '(body_shapes upper_shapes lower_shapes foot_shapes) (crew-shapes frame))
	;how a part is slow to turn is as its first box is
	(defq knee_high (+ ankle_high lower_long) hip_high (+ knee_high upper_long)
		part-put (lambda (x high z weight shapes)
			(defq part (. world :part (put x high z) (second (first shapes)) weight turn))
			(. world :shapes part shapes)
			part)
		body (part-put +double_0 body_high +double_0 body_weight body_shapes) uppers (nums) lowers (nums) feet (nums) hips (nums) knees (nums) ankles (nums))
	(each (lambda ((x z &))
			(defq x (n2d x) z (n2d z) upper (part-put x upper_high z upper_weight upper_shapes) lower (part-put x lower_high z lower_weight lower_shapes)
				foot (part-put x foot_high z foot_weight foot_shapes))
			(push uppers upper)
			(push lowers lower)
			(push feet foot)
			(push ankles (if wheels (. world :hinge lower foot (put x ankle_high z) across) (. world :ball lower foot (put x ankle_high z) up across +ankle_far (if (= (crew-legs kind) 2) +ankle_twist))))
			(push hips (. world :hinge body upper (put x hip_high z) across (neg +hip_far) +hip_far))
			(push knees (. world :hinge upper lower (put x knee_high z) across +double_0 +knee_far)))
		(elem-get frame +frame_legs))
	(list body uppers lowers feet hips knees ankles))

(defun robot-mate (world)
	; (robot-mate world) -> id
	;after the one robot there is in a world, room for all the parts one may
	;have, then those of the mate it may meet, the first of them, all of them
	;gone, till (mate-as) and ./robot_squad.shader say what and where they are
	(times (- +robot_part_size (length (get :places world))) (gone-part world))
	(defq from (gone-part world))
	(times (dec +robot_part_size) (gone-part world))
	from)

(defun mate-as (world kind)
	; (mate-as world kind) -> world
	;the mate that may be met one of a kind, its body as heavy as
	;all of it
	(defq weight (crew-weight kind))
	(each (# (.-> world (:shapes (+ +thing_part_mate (!)) %0) (:away (+ +thing_part_mate (!)) (if (= (!) 0) weight (* weight +limb_part))))) (part-shapes (elem-get +crew_frames kind)))
	world)

(defun crew-plan (kind)
	; (crew-plan kind) -> doubles
	;a kind as the kernels have it, a +plan
	(defq frame (elem-get +crew_frames kind) out (fill (cap +plan_size (doubles)) +plan_size +double_0) world (Jointed)
		put (lambda (from vals) (each (# (elem-set out (+ from (!)) %0)) vals)))
	(robot-make world kind (doubles +double_0 +double_0 +double_0) (quat-unity))
	(robot-mate world)
	(bind '(& upper lower) (doubles-of (elem-get frame +frame_lengths)))
	(put 0 (doubles (n2d (crew-legs kind)) (n2d (first (elem-get frame +frame_highs))) upper lower (* +leg_reach (+ upper lower)) (* +leg_fold (+ upper lower)) (/ +press_weight (crew-weight kind))
		;its top, that of the highest of its body's boxes
		(+ (n2d (first (elem-get frame +frame_highs))) (reduce (lambda (top (at half &ignore)) (max top (+ (second at) (second half)))) (first (crew-shapes frame)) +double_0))))
	;how fast its trot goes: a foot back all of its stride in half of it, or its
	;wheels round
	(bind '(& step_far strides & & roll) (rest (doubles-of (elem-get frame +frame_gait))))
	(elem-set out +plan_quick (if (> roll +double_0) (* roll (last (doubles-of (elem-get frame +frame_highs)))) (* +double_4 step_far strides)))
	(elem-set out +plan_upright (crew-upright kind))
	(put +plan_leg_most (doubles-of (elem-get frame +frame_leg_motor)))
	(put +plan_foot_most (doubles-of (elem-get frame +frame_foot_motor)))
	(put +plan_stand_high (doubles-of (elem-get frame +frame_gait)))
	(put +plan_phase (doubles-of (map (const third) (elem-get frame +frame_legs))))
	(put +plan_stand (apply (const cat) (slice (get :places world) 0 +robot_part_size)))
	;how far it reaches to a side and ahead, as it stands
	(each! (lambda (place shapes)
			(each (lambda ((at half &ignore))
					(defq reach (nums-add (nums-abs (nums-add place at)) half))
					(elem-set out +plan_wide (max (elem-get out +plan_wide) (first reach)))
					(elem-set out +plan_long (max (elem-get out +plan_long) (third reach)))) shapes))
		(list (get :places world) (get :shapes world)) 0 (inc (* (crew-legs kind) 3)))
	out)

(defun robot-limp (world robot)
	; (robot-limp world robot)
	;all its motors let go of
	(each (# (. world :drive %0 :nil :nil :nil +hip_drag)) (cat (elem-get robot +robot_hips) (elem-get robot +robot_knees)))
	(each (# (. world :drive %0 :nil :nil :nil +foot_drag)) (elem-get robot +robot_ankles)))

;module
(export-symbols '(doubles-of crew-shapes part-shapes crew-legs crew-upright crew-weight robot-make robot-mate mate-as crew-plan robot-limp))
(env-pop)
