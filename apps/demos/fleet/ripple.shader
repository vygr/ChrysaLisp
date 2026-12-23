;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A ripple on a shield where a shot met it, for ./hole_frame.shader: a
; ring that goes out from there, what is behind it bent as it passes, as
; the bomb bends it, and magenta along it, less within.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defconst ripple_colour (vec3 1.0 0.12 0.85))

(defun ripple_ring :float (:vec3 d :vec4 hit :float strength)
	;how much of the ring is at a way out, one long: hit the way to where
	;the shot met it, one long, and how wide the ring is seen by now
	(if (<= strength 0.0) (return 0.0))
	(defq h (:xyz hit) far (length (- d (* h (dot d h)))) wide (max (:w hit) 0.0001) k (/ (- far wide) (* 0.22 wide)))
	(if (<= (dot d h) 0.0) (return 0.0))
	(* strength (max (exp (- 0.0 (* k k))) (if (< far wide) (* 0.3 (/ far wide)) 0.0))))

(defun ripple_bend :vec3 (:vec3 d :vec4 hit :float ring)
	;that way bent by so much of the ring, toward its middle
	(defq h (:xyz hit) p (- d (* h (dot d h))))
	(normalize (- d (* p (* 0.3 ring)))))
