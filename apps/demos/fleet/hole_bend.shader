;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A way out from the eye, bent by the black hole bomb, for what is drawn by
; its way alone, the sky and the planet: as a lens of a point does, by the
; square of how wide its ring is seen over how far off it the way is, so
; the ring is what is right behind it, and inside that all is turned over.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun hole_bend :vec3 (:vec3 d :vec4 hole)
	;d one long; hole the way to it, one long, and how wide its ring is
	;seen, 0 if there is none, or it is behind
	(defq h (:xyz hole) p (- d (* h (dot d h))) far (max (dot p p) "0.000001"))
	(if (and (> (:w hole) 0.0) (> (dot d h) 0.0))
		(normalize (- d (* p (/ (* (:w hole) (:w hole)) far))))
		d))
