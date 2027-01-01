;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The shade of lib/gpu/shadows.inc judged, a pixel shader for
; tests/lib/gpu/shadows.lisp: beside what the maps say of a place, what a
; line from it to the light says, and four lines round it, as far off as
; the edge of a shade is soft. Red where the maps have it dark and every
; line is in the light, green where they have it lit and none is, blue
; wherever the light could reach.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadows.shader")
(defbuffer tris :float :read)
(definput :vec3 sun)
(definput :float slack)
(definput :int count)
(defvarying :vec3 place facing)
;1 if a line from p to the light meets no triangle, each three corners
(defun free :float (:vec3 p)
	(defq open 1.0)
	(for (i 0 2000)
		(if (>= i count) (break))
		(defq k (* i 9) a (vec3 (elem-get tris k) (elem-get tris (+ k 1)) (elem-get tris (+ k 2)))
			e1 (- (vec3 (elem-get tris (+ k 3)) (elem-get tris (+ k 4)) (elem-get tris (+ k 5))) a)
			e2 (- (vec3 (elem-get tris (+ k 6)) (elem-get tris (+ k 7)) (elem-get tris (+ k 8))) a)
			h (cross sun e2) det (dot e1 h))
		(when (> (abs det) 0.000001f)
			(defq s (- p a) u (/ (dot s h) det) q (cross s e1) v (/ (dot sun q) det) t (/ (dot e2 q) det))
			(when (and (>= u 0.0) (>= v 0.0) (<= (+ u v) 1.0) (> t 0.004))
				(setq open 0.0)
				(break))))
	open)
;a place e across the light, kept on the face
(defun slid :vec3 (:vec3 p n e)
	(- (+ p e (* n 0.002)) (* sun (/ (dot e n) (max 0.02 (dot sun n))))))
(defun main :vec4 (:vec2 frag)
	(defq n (normalize facing) toward (dot n sun))
	(if (<= toward 0.02) (return (vec4 0.0 0.0 0.0 1.0)))
	(defq lit (shadows-reach place n sun)
		x (* slack (normalize (cross sun (vec3 0.3 0.9 0.2)))) y (cross x sun)
		a (free (slid place n (vec3 0.0))) b (free (slid place n x)) c (free (slid place n (* x -1.0)))
		d (free (slid place n y)) e (free (slid place n (* y -1.0)))
		least (min a (min (min b c) (min d e))) most (max a (max (max b c) (max d e))))
	;dark where all round it is in the sun; lit where none is; in view
	(vec4 (clamp (- least lit) 0.0 1.0) (clamp (- lit most) 0.0 1.0) (+ 0.3 (* 0.7 lit)) 1.0))
