;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The glow about a bolt of light or a missile, a pixel shader,
; lib/gpu/bolts.inc's (bolt-glow). It goes with part_vertex.shader, a
; flat strip facing the eye along the bolt as it is seen: its colour,
; faint, fading out from the bolt's edge round the line it is seen as, a
; capsule, so one seen end on has a round halo; seen through, so what is
; behind it shows and its hard edges are softened.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;seen through, drawn after what is not
(defseen)

;its colour, how much of what is behind it it hides at the bolt's edge;
;the strip's half width and half length, half the length the bolt is
;seen as, and half its width
(definput :vec3 colour)
(definput :float most half len seg inner)

;where on the strip, across -1 to 1, along 0 to -1
(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(defq u (* (abs (:x local)) half) v (* (abs (+ (* (:z local) 2.0) 1.0)) len)
		d (length (vec2 u (max (- v seg) 0.0)))
		a (- 1.0 (clamp (/ (- d inner) (- half inner)) 0.0 1.0)))
	(vec4 (min (* colour 1.3) (vec3 1.0)) (* most a a)))
