;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a fish, a vertex shader, for fish_lit.shader.
;
; A vertex where it is on the fish and its normal, fish.inc, its nose
; at x 1/2 and its tail at -1/2, beating: a wave down the body from
; behind the head, side to side, the more the nearer the tail, as fast
; as the fish swims and in a time of its own; a ray's wings flapping
; instead, up and down, a wave out to their tips. Then placed by the fish's
; matrix, the way it swims, its length, and by that of the view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the fish in the world, how the world is seen, and where from
(definput :mat4 model lens)
(definput :vec3 eye)
;its kind, its own time in the beat, how fast it beats, and how far its
;tail swings, of its length; and the time, seconds
(definput :vec4 fish)
(definput :float time)

(defattr :vec4 position)
(defattr :vec3 normal)
;1 for an eye
(defattr :float paint)

(defvarying :vec3 place facing)
(defvarying :float far)
(defvarying :vec3 local)
(defvarying :float kind eyeball)

(defun main :vec4 ()
	(defq back (clamp (/ (- 0.3 (:x position)) 0.8) 0.0 1.0) ray (clamp (- (:x fish) 2.0) 0.0 1.0)
		swing (* (sin (+ (* time (:z fish)) (:y fish) (* (:x position) 6.0))) (:w fish) (+ (* back back) (* 0.15 back)))
		;a ray's wings flap, a wave out to their tips
		wing (abs (:z position))
		flap (* (sin (- (+ (* time (:z fish)) (:y fish)) (* wing 4.0))) (:w fish) wing wing 4.0)
		bent (vec4 (:x position) (+ (:y position) (* ray flap)) (+ (:z position) (* (- 1.0 ray) swing)) 1.0)
		at (* model bent))
	;the model from the eye, small numbers, the world's place from it
	(setq place (+ (:xyz at) eye) local (:xyz position) kind (:x fish) eyeball paint
		facing (:xyz (* model (vec4 normal 0.0)))
		far (length (:xyz at)))
	(* lens at))
