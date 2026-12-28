;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Plates, functions for a shader that bakes a sheet of panels to
; import: how far a place is outside a rectangle, a shape of that
; distance with a soft edge, and a dome. No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far p is outside the rectangle of middle c and half size h, less
;than 0 inside
(defun rect :float (:vec2 p c h)
	(defq d (- (abs (- p c)) h))
	(+ (min (max (:x d) (:y d)) 0.0) (length (max d 0.0))))

;1 inside a shape of distance dist, 0 outside, the step soft over w
(defun inside :float (:float dist w)
	(clamp (/ (- w dist) (* 2.0 w)) 0.0 1.0))

;a dome of radius r at a distance dist from its middle, 1 high
(defun dome :float (:float dist r)
	(defq t (clamp (/ dist r) 0.0 1.0))
	(sqrt (- 1.0 (* t t))))
