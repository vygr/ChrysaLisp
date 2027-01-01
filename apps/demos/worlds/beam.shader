;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the column of light a jump takes the ball in and gives it back
; in, a pixel shader for ./level_vertex.shader on a disc made tall: motes
; that rise and wink in it, more of them half way through, added to what
; is behind.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;its colour, how much of it there is, 0 to 1, and the time
(definput :vec3 colour)
(definput :float strong seconds)

(defseen)

(defvarying :vec3 place facing local skin shade_at)

;how bright the motes of one size are at a place on the column, p round
;it and up it
(defun motes :float (:vec2 p :float rise)
	(defq q (- p (vec2 0.0 (* seconds rise))) i (floor q) f (- (fract q) (vec2 0.5))
		own (lattice2 (mod i 97.0)) wink (+ 0.5 (* 0.5 (sin (+ (* own 40.0) (* seconds (+ 9.0 (* own 9.0))))))))
	(* (ease 0.45 0.8 own) wink (- 1.0 (ease 0.0 0.45 (length f)))))

(defun main :vec4 (:vec2 frag)
	(defq round (* 3.0 (atan2 (:z local) (:x local))) high (:y local) r (length (:xz local))
		glitter (+ (motes (vec2 (* round 2.0) (* high 9.0)) 7.0) (motes (vec2 (* round 4.0) (* high 17.0)) 11.0))
		;the top is open, the column goes to nothing up it
		thin (* (- 1.0 (* 0.8 high)) (if (> (:y facing) 0.9) 0.0 1.0)) a (clamp (* strong thin (+ 0.13 (* 0.95 glitter))) 0.0 1.0))
	(vec4 (min (+ colour (* (vec3 1.0) glitter 0.8)) (vec3 1.0)) a))
