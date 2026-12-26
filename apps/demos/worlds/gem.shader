;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what crystal and agate are made of, for ./geode.shader and the
; room it is in, ./geode_room.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;facets, one to a square, each about a place of its own in it: how far it is
;to the edge of the one a place is in, and two numbers of that one's own
(defun facet-at :vec3 (:vec2 p)
	(defq i (floor p) f (fract p) near 9.0 next 9.0 whose (vec2 0.0))
	(for (y -1 2)
		(for (x -1 2)
			(defq g (vec2 (float x) (float y)) c (+ i g) d (- (+ g (vec2 (lattice2 c) (lattice2 (+ c (vec2 37.0 17.0))))) f) far (dot d d))
			(cond
				((< far near) (setq next near near far whose c))
				((< far next) (setq next far)))))
	(vec3 (- (sqrt next) (sqrt near)) (lattice2 (+ whose (vec2 5.0 71.0))) (lattice2 (+ whose (vec2 53.0 3.0)))))

;specks that flash, one in some of the squares, each only from its own way
(defun glint-at :float (:vec2 p :vec3 to_eye)
	(defq i (floor p) own (lattice2 i) way (normalize (vec3 (- (lattice2 (+ i (vec2 3.0 8.0))) 0.5) 0.7 (- (lattice2 (+ i (vec2 9.0 2.0))) 0.5))))
	(* (ease 0.5 0.9 own) (pow (max (dot way to_eye) 0.0) 24.0) (- 1.0 (ease 0.1 0.45 (length (- (fract p) (vec2 0.5)))))))

;agate, bands about hearts of it that wander, its colour and how much of
;that shines through from under it
(defun agate-at :vec4 (:vec2 at)
	(defq w (* 0.5 (vec2 (noise2 (* 0.9 at)) (noise2 (+ (* 0.9 at) (vec2 13.0 41.0))))) h (+ (noise2 (+ (* 0.55 at) w)) (* 0.22 (noise2 (* 2.3 (+ at w)))) (* 0.03 (noise2 (* 11.0 at))))
		band (* 9.0 h) i (floor band) f (fract band) own (lattice2 (vec2 i 3.0)) thin (+ 0.75 (* 0.25 (sin (* 44.0 h))))
		colour (if (< own 0.3) (mix (vec3 0.1 0.24 0.5) (vec3 0.2 0.5 0.7) f) (if (< own 0.55) (mix (vec3 0.42 0.18 0.32) (vec3 0.66 0.36 0.44) f) (if (< own 0.8) (mix (vec3 0.3 0.12 0.5) (vec3 0.6 0.36 0.8) f) (vec3 0.66 0.6 0.64)))))
	(vec4 (* colour thin) (+ 0.07 (* 0.22 (ease 0.6 1.0 h)))))
