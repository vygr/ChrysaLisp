;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A craft flown by hand, any way up: the pointer is the stick, it turns to
; where that points, the faster the further from the middle, keys roll it,
; and keys thrust it along its own ways, each got up to while held and
; eased off let go. It is Fleet's fighter's, and Voxel's.
;
; What is flown keeps how it is turned, a quaternion, how fast it spins about
; its own right, up and back, radians a second, and how fast it goes its own
; right, up and forward. A spin about its right is the nose up, about its up
; the nose left, about its back a roll to the left.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")
(import "././math/quaternion.inc")
(import "././consts/numbers.inc")

;module
(env-push)

(defun helm-stick (s dead)
	; (helm-stick s dead) -> double
	;the pointer's place across or up the picture, -1 to 1, as a stick's:
	;none in the middle, as far as dead, then from 0 to 1 at the edge
	(defq a (abs s))
	(if (<= a dead) +double_0
		(* (if (< s +double_0) +double_-1 +double_1) (/ (- a dead) (- +double_1 dead)))))

(defun helm-turn (turn spin asked ease dt)
	; (helm-turn turn spin asked ease dt) -> (turn spin)
	;on by dt, the spin come to what is asked of it over ease, seconds
	(setq spin (vec-lerp spin asked (min +double_1 (/ dt ease))))
	(defq angle (* (sqrt (nums-dot spin spin)) dt))
	(list (if (> angle +double_0) (quat-unit (quat-mul turn (quat-axis-angle (vec-norm spin) angle))) turn) spin))

(defun helm-vel (vel asked change ease)
	; (helm-vel vel asked change ease) -> doubles
	;how fast it goes each of its own ways, brought to what is asked of it,
	;by change at most, or eased off, by ease, where nothing is
	(apply (const doubles) (map (lambda (v a)
			(defq most (if (= a +double_0) ease change))
			(max (- v most) (min (+ v most) a)))
		vel asked)))

(defun helm-way (turn vel)
	; (helm-way turn vel) -> doubles
	;how fast it goes, in the world
	(bind '(right up back) (quat-axes turn))
	(bind '(vr vu vf) vel)
	(nums-add (nums-add (nums-scale right vr) (nums-scale up vu)) (nums-scale back (neg vf))))

;module
(export-symbols '(helm-stick helm-turn helm-vel helm-way))
(env-pop)
