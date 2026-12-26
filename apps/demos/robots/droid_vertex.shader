;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid, its vertex shader: a corner of a mesh of ./droid.inc, where it
; is in the world and on its part, and what it is made of there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 model lens sun_lens)
(definput :float sun_push)

;the last is not used, it is there for the corners to be the course's size
(defattr :vec3 position normal mark spare)

(defvarying :vec3 place facing made sun_at stood)

(defun main :vec4 ()
	(defq at (* model (vec4 position 1.0)))
	(setq place (:xyz at) made mark stood position
		facing (:xyz (* model (vec4 normal 0.0)))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(* lens at))
