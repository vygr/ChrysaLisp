;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A fire, a pixel shader, with fire_vertex.shader, lib/gpu/fires.inc:
; flames of noise going up, white hot at the heart and the foot, through
; orange to a deep red where they end, licking and torn, no two fires the
; same. Seen through, so drawn after the sky.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defseen)

;the time, seconds
(definput :float seconds)

(defvarying :vec2 uv)
(defvarying :float heat seed)

;a flame's colour and how much it hides, at a place across and up it
(defun flame :vec4 (:vec2 p :float t own)
	;three sizes of noise going up it, the finer the faster: it bends the
	;flame, tears its top into tongues and eats it away, the more the higher
	(defq x (:x p) y (:y p) rise (+ (* t 1.1) (* own 40.0))
		a (noise2 (vec2 (+ (* x 1.6) (* own 31.0)) (- (* y 1.4) rise)))
		b (noise2 (vec2 (+ (* x 4.2) (* own 73.0)) (- (* y 3.4) (* rise 2.2))))
		c (noise2 (vec2 (+ (* x 9.0) (* own 17.0)) (- (* y 7.5) (* rise 4.0))))
		n (+ (* 0.45 a) (* 0.35 b) (* 0.2 c)) bent (+ x (* (- a 0.5) 1.2 y))
		;how deep in the flame it is, a heap at the foot, less up it, torn
		;by the noise, the foot round and ragged, never a straight edge
		deep (- 1.0 (* bent bent 1.5) (* y 0.75)) left (- deep (* 1.25 (- 1.0 n) (+ 0.35 (* 1.1 y))))
		much (* (ease 0.0 0.28 left) (ease 0.0 0.16 (- y (* 0.3 x x) (* 0.16 (- 1.0 n)))) (- 1.0 (ease 0.75 1.0 (abs x))) (- 1.0 (ease 0.85 1.0 y))))
	(vec4 (mix (mix (vec3 0.62 0.07 0.01) (vec3 1.0 0.36 0.04) (ease 0.0 0.3 left)) (vec3 1.0 0.85 0.45) (ease 0.28 0.75 left)) much))

(defun main :vec4 (:vec2 frag)
	(defq c (flame uv seconds seed))
	(vec4 (:xyz c) (* (:w c) (ease 0.0 0.3 heat))))
