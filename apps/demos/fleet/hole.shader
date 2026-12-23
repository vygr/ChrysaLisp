;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The black hole bomb, a pixel shader, apps/demos/fleet/bomb.inc. It goes
; with part_reversed_vertex.shader, a flat square facing the eye, as
; (bolt-glow) places it: black to its edge, a thin bright ring of the light
; that goes round it, a glow that fizzes as it burns away, and faint, the
; ring where what is behind it is bent round it, which the sky's shader
; draws bent, hole_bend.shader. Hot, it is blue white and its glow strong;
; grown and cooler, more orange, and fainter.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;seen through, drawn after what is not
(defseen)

;how far out the square goes, of its own size, how hot it is, 1 to 0, its
;clock, seconds, and how far out the bent ring is, of its size
(definput :float half heat clock bent)

;where on the square, across -1 to 1, along 0 to -1
(defvarying :vec3 place facing local)

(defconst hot (vec3 0.62 0.80 1.0) cool (vec3 1.0 0.56 0.22))

(defun hump :float (:float x wide)
	;1 at 0, and away either side of it
	(defq k (/ x wide))
	(exp (- 0.0 (* k k))))

(defun main :vec4 (:vec2 frag)
	(defq p (* (vec2 (:x local) (+ (* (:z local) 2.0) 1.0)) half) r (max (length p) 0.001) way (/ p r)
		tint (mix cool hot heat)
		fizz (noise3 (vec3 (* way 7.0) (- (* r 1.5) (* clock 9.0))))
		round (hump (- r 1.10) 0.09)
		out (max (- r 1.0) 0.0)
		glow (* (+ 0.25 (* 0.75 heat)) (+ 0.35 (* 1.1 fizz fizz)) (exp (- 0.0 (* out 1.5))))
		far (* 0.22 (hump (- r bent) 0.12))
		shut (- 1.0 (ease 0.94 1.03 r)) edge (- 1.0 (ease (* half 0.7) half r))
		light (* (+ round glow far) (- 1.0 shut)))
	(vec4 (* (- 1.0 shut) (min (* (mix tint (vec3 1.0) (* round 0.7)) (+ 0.4 light)) (vec3 1.0))) (* edge (max shut (min light 1.0)))))
