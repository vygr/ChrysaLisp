;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the top of the water of a level, a vertex shader for
; ./water.shader: ./shape.inc's (shape-water), each corner as high as the
; water has heaped up there, or run away from. mark is where a corner is
; along the run it is in, east and south, below 0 one end to over it the
; other, and which ways it is open, ./roll.inc's (roll-open). position's y
; is how high the floor is there, a slope's or a chute's over 0, or below 0
; how much of the water has gone, down the hole or a pit, all at -1. normal
; is the same three of before the last gate was opened, along, high, along,
; and opened how far it has gone from that to this, 0 to 1. local's y is how
; deep it is over the floor, below 0 where there is none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 model lens sun_lens)
(definput :float sun_push opened)
;how far the water has gone east and south, and how fast
(definput :vec4 wash)

(defattr :vec3 position normal mark)

(defvarying :vec3 place facing local skin sun_at)

;how deep it is at rest, how much more for all of a run's way, and the most,
;just under the top of a wall
(defconst rest 0.17 heap 0.32 most 0.46)

(defun main :vec4 ()
	(defq along (mix (:xz normal) (:xy mark) opened) floor_at (mix (:y normal) (:y position) opened)
		deep (+ rest (* heap (dot along (:xy wash))))
		;as it comes to the top it goes up less and less
		up (max floor_at 0.0) left (+ 1.0 (min floor_at 0.0))
		high (* left (if (> deep 0.3) (- most (* (- most 0.3) (exp (/ (- 0.3 deep) (- most 0.3))))) deep))
		;what is wet, and has none on it, is just over the floor
		at (* model (vec4 (:x position) (max high (+ up (if (> up 0.0) 0.012 0.004))) (:z position) 1.0)))
	(setq place (:xyz at) local (vec3 (:x position) (- high up) (:z position)) skin (vec3 along (:z mark))
		;the way its top faces, the same all over a level, or where one cell
		;meets the next would show
		facing (- (vec3 0.0 1.0 0.0) (* 0.1 (vec3 (:x wash) 0.0 (:y wash))))
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(* lens at))
