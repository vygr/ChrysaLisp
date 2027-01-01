;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "./rooms.inc")
(import "apps/games/low_water/hunt.inc")

(report-header "Low Water: what the machines do")

(defq tick (dbl 0.0166667) hall (room-of '(
	"#######"
	"#     #"
	"#  X  #"
	"#     #"
	"###G###"
	"# PS33#"
	"#######"))
	;the middle of the hall, where the runner stands
	mid_x (dbl 9) mid_z (dbl -6))
(defun facing-off (m &rest vals)
	; (facing-off m [key val] ...) -> game
	;the runner in the hall, its gate open, and a machine
	(apply (const game-in) (cat (list hall :x mid_x :z mid_z :gate_open :t :gate_time +double_5 :machines (list m)) vals)))
(defun steps (g n &optional each_step)
	; (steps g n [each_step]) -> g
	;n steps of the machines, each_step called with g before each
	(times n
		(if each_step (each_step g))
		(def g :events (list) :effects (list))
		(machines-step g tick)
		(bodies-step g tick)
		(def g :time (+ (get :time g) tick)))
	g)
(defun lost-by (m n &rest vals)
	; (lost-by m n [key val] ...) -> hull lost
	(- 100 (get :health (steps (apply (const facing-off) (cat (list m) vals)) n))))

;turning
(defq m (machine-make :warden +double_0 +double_0))
(turn-toward m +double_1 +double_1/4)
(assert-eq "it turns by no more than it can" +double_1/4 (get :yaw m))
(turn-toward m (dbl 6.2) +double_1)
(assert-true "the short way round" (< (get :yaw m) +double_0))

;asleep till the gate opens
(defq m (machine-make :crawler mid_x (dbl -3) :alert :t) g (facing-off m :gate_open :nil))
(steps g 30)
(assert-eq "behind a shut gate nothing stirs" (dbl -3) (get :z m))

;a crawler
(defq m (machine-make :crawler mid_x (dbl -2.6) :alert :t) g (facing-off m))
(steps g 1)
(assert-true "a crawler in range crouches, and warns" (and (eql (get :mode m) :windup) (event? g :warning)))
(assert-eq "the fight is on" 2 (get :intensity g))
(steps g 40)
(assert-eq "then it leaps" :pounce (get :mode m))
(steps g 25)
(assert-eq "one who stands still is caught" 76 (get :health g))
(defq m (machine-make :crawler mid_x (dbl -2.6) :alert :t) g (facing-off m))
(steps g 90 (# (if (find (get :mode m) '(:windup :pounce)) (def %0 :x (+ (get :x %0) (dbl 0.05))))))
(assert-eq "one who steps aside is not" 100 (get :health g))
(assert-true "up on a walkway one is out of its reach"
	(= (lost-by (machine-make :crawler mid_x (dbl -5.2) :alert :t) 60 :feet (dbl 1.2)) 0))
(assert-true "close to it bites" (>= (lost-by (machine-make :crawler mid_x (dbl -5.2) :alert :t) 3) 20))

;a skitter
(defq m (machine-make :skitter mid_x (dbl -5.4) :health 1) g (steps (facing-off m) 2))
(assert-list-eq "a skitter bites and is off" '(91 :recover) (list (get :health g) (get :mode m)))
(defq near (abs (- (get :z m) mid_z)))
(steps g 15)
(assert-true "back out" (> (abs (- (get :z m) mid_z)) near))

;a warden
(defun slam (back)
	; (slam back) -> (hull left, mode)
	(defq m (machine-make :warden mid_x (dbl -4.1) :health 8 :yaw +double_0 :alert :t) g (facing-off m))
	(steps g 50 (# (and back (eql (get :mode m) :windup) (def %0 :z (- (get :z %0) (dbl 0.06))))))
	(list (get :health g) (get :mode m)))
(assert-list-eq "a warden slams who stays, and vents" '(72 :vent) (slam :nil))
(assert-list-eq "who backs off is spared" '(100 :vent) (slam :t))

;a sentinel
(defq m (machine-make :sentinel mid_x (dbl -2) :health 5 :yaw +double_pi) g (facing-off m :sector 0 :z (dbl -7)))
(steps g 3)
(assert-eq "one that faces away does not fire" :nil (get :charging m))
(steps g 60)
(assert-true "it comes round, and charges" (get :charging m))
(assert-eq "it does not miss who stands" 86 (get :health (steps g 45)))
(defq m (machine-make :sentinel mid_x (dbl -2) :yaw +double_0) g (facing-off m :z (dbl -7)))
(steps g 40 (# (and (get :charging m) (< (get :attack_time m) (dbl 0.2)) (def %0 :x (+ (get :x %0) (dbl 0.09))))))
(assert-eq "it does who steps aside at the last" 100 (get :health g))
(defq m (machine-make :sentinel mid_x (dbl -2) :yaw +double_0) g (facing-off m :x (dbl 100) :z (dbl -100)) turns (list))
(steps g 180 (lambda (&ignore) (push turns (get :yaw m))))
(assert-true "with no one in sight its head sweeps" (> (- (reduce max turns) (reduce min turns)) (dbl 0.3)))

;a drone
(defq m (machine-make :drone mid_x (dbl -3) :health 2 :lift +double_1) g (steps (facing-off m) 60))
(assert-true "a drone rises to hover" (> (get :lift m) (dbl 1.9)))
(assert-true "and its bolts hurt" (< (get :health (steps g 200)) 100))

;an eel, in a lock of deep water
(defq pool (room-of '(
	"#######"
	"#  X  #"
	"###G###"
	"#PLLL3#"
	"#SLLL3#"
	"#######")))
(defun swim (x z feet n &rest vals)
	; (swim x z feet n [key val] ...) -> game
	(defq m (machine-make :eel (dbl 9) (dbl -10.5)))
	(steps (apply (const game-in) (cat (list pool :x x :z z :feet feet :lock_level (dbl 1.22) :lock_filling :t
		:machines (list m)) vals)) n))
(defq g (swim (dbl 7) (dbl -9) (dbl 0.77) 240) m (first (get :machines g)))
(assert-true "an eel hunts a swimmer, the gate shut or not" (< (get :health g) 100))
(assert-true "its body is where it has been" (> (length (get :trail m)) 3))
(assert-true "and it keeps to its water" (in-lock? g (get :x m) (get :z m)))
(assert-eq "one on the dry walkway is out of reach" 100 (get :health (swim (dbl 15) (dbl -10.5) (dbl 1.2) 240)))
(assert-eq "drained it is gone" +double_0 (get :stride (first (get :machines (swim (dbl 7) (dbl -9) +double_0 60 :lock_level +double_0)))))

;the rig, facing plus z, its beam from minus z round
(defun rig-game (cores &rest vals)
	; (rig-game cores [key val] ...) -> game
	(defq m (machine-make :rig mid_x (dbl -2) :health (reduce (const +) cores) :cores cores :attack_time (dbl 0.1) :angle (dbl -0.1)))
	(apply (const facing-off) (cat (list m) vals)))
(assert-eq "no core gone" 0 (rig-phase (first (get :machines (rig-game '(6 6 6))))))
(assert-eq "one beam" 1 (length (rig-beams (first (get :machines (rig-game '(0 6 6)))))))
(assert-eq "two when it is desperate" 2 (length (rig-beams (first (get :machines (rig-game '(0 0 6)))))))
(assert-eq "its beam cuts" 82 (get :health (steps (rig-game '(6 6 6)) 20)))
(assert-eq "one who jumps it is not cut" 100 (get :health (steps (rig-game '(6 6 6) :feet (dbl 0.6)) 20)))
(assert-eq "whole it launches nothing" 1 (length (get :machines (steps (rig-game '(6 6 6)) 20))))
(assert-eq "a core gone, a skitter" 2 (length (get :machines (steps (rig-game '(0 6 6)) 20))))
(assert-true "each kind has a step of its own"
	(every (# (. *machine_steps* :find %0)) '(:crawler :skitter :warden :sentinel :eel :drone :rig)))
(machine-step (defq g (facing-off (defq m (machine-make :skitter mid_x (dbl -2) :delay +double_1)))) m tick)
(assert-true "one that lay in wait is said to come out" (event? g :emerge))

;round what is in the way: no straight line to the runner, or one too thin
(defq maze (room-of '("#########" "#   X   #" "#       #" "# ##### #" "#  c    #" "#       #" "###G#####" "# S P   #" "#########")))
(defun chased (kind x z seconds)
	; (chased kind x z seconds) -> metres
	;how near one comes to a runner behind a wall in so long
	(defq m (machine-make kind (n2d x) (n2d z) :health 9 :alert :t) near (dbl 100)
		g (game-in maze :x (dbl 12) :z (dbl -5) :gate_open :t :gate_time +double_5 :machines (list m)))
	(steps g (* 60 seconds) (lambda (g) (def g :health 100) (setq near (min near (flat-dist (get :x m) (get :z m) (get :x g) (get :z g))))))
	near)
(assert-true "a crawler comes round a wall" (< (chased :crawler 12 -12 12) +double_2))
(assert-true "from hard against its corner" (< (chased :crawler 19.9 -10.4 12) +double_2))
(assert-true "a skitter" (< (chased :skitter 12 -12 12) +double_2))
(assert-true "and a warden, wider than the way is known to be" (< (chased :warden 12 -11.2 25) +double_3))
