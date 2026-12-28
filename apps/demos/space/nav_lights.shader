;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, a near light, a buoy's, a ping's or the ship's own, on what it
; is by: the buoys, the rocks and the visitor import it. No inputs, no
; main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far off such a light is half as bright
(defconst nav_reach 80.0)

;the light of one at a place on a face, as much as the face is turned
;to it and a glow that wraps round past its side, and less the further
;off
(defun nav-light :vec3 (:vec3 p n at colour)
	(defq v (- at p) d (length v) turned (dot n (/ v d)))
	(* colour (/ (+ (max turned 0.0) (* 0.35 (max (/ (+ turned 0.6) 1.6) 0.0)))
		(+ 1.0 (* (/ d nav_reach) (/ d nav_reach))))))

;one seen in polished metal, a hot glint where the bounce goes toward it,
;fading as it is further
(defun nav-glint :vec3 (:vec3 p bounce at colour)
	(defq v (- at p) d (length v))
	(/ (* colour (* 3.0 (pow (max (dot bounce (/ v d)) 0.0) 60.0)))
		(+ 1.0 (* (/ d nav_reach) (/ d nav_reach)))))
