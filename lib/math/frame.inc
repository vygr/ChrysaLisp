;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A frame, (at turn): where what is made in a frame of its own, a ship, a
; turret on it, a robot, is and how it is turned in another, turn a
; quaternion, and places taken into it and out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./quaternion.inc")
(import "./matrix.inc")

(defun frame-in (p (at turn))
	; (frame-in p frame) -> doubles
	;a place in the frame a frame is in, in it
	(quat-vec3-rot (quat-conj turn) (nums-sub p at)))

(defun frame-ray (from way (at turn))
	; (frame-ray from way frame) -> (from way)
	;a line in the frame a frame is in, a place and its way, in it: what is
	;boxes square to a frame of their own is met there, (ray-box)
	(defq back (quat-conj turn))
	(list (quat-vec3-rot back (nums-sub from at)) (quat-vec3-rot back way)))

(defun frame-out (p (at turn))
	; (frame-out p frame) -> doubles
	;a place in a frame, in the one it is in
	(nums-add at (quat-vec3-rot turn p)))

(defun frame-on ((at turn) (on_at on_turn))
	; (frame-on frame on) -> frame
	;a frame that is on in another, in the one that one is in
	(list (nums-add at (quat-vec3-rot turn on_at)) (quat-mul turn on_turn)))

(defun frame-back ((at turn))
	; (frame-back frame) -> frame
	;what a frame is in, in it
	(defq back (quat-conj turn))
	(list (quat-vec3-rot back (nums-scale at +double_-1)) back))

(defun frame-model ((at turn))
	; (frame-model frame) -> mat4
	(bind '(x y z) (quat-axes turn))
	(mat4x4-axes x y z at))
