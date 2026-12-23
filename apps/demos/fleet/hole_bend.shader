;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A way out from the eye, bent by the black hole bomb, for what is drawn by
; its way alone, the sky and the planet: as a lens of a point does, by the
; square of how wide its ring is seen over how far off it the way is, so
; the ring is what is right behind it, and inside that all is turned over.
; It fades from 1.2 rings out to none at 2.4, +hole_bends of the app: no
; real one's, whose goes on for ever, but what is round it is seen as it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun hole_bend :vec3 (:vec3 d :vec4 hole)
	;d one long; hole the way to it, one long, and how wide its ring is
	;seen, 0 if there is none, or it is behind
	(defq h (:xyz hole) p (- d (* h (dot d h))) far (max (dot p p) "0.000001") wide (* (:w hole) (:w hole)))
	(if (and (> (:w hole) 0.0) (> (dot d h) 0.0))
		(normalize (- d (* p (* (/ wide far) (clamp (/ (- (* 5.76 wide) far) (* 4.32 wide)) 0.0 1.0)))))
		d))
