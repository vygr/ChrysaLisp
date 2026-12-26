;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the plain robot: four legs of two boxes each, a body, a head and an eye. It
; stands at the start of a course to show how big one is to it, and does no
; more, till joints with motors hold its parts together,
; docs/ai_digest/robots_design.md.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./course.inc")

;module
(env-push)

(defun plain-boxes ()
	; (plain-boxes) -> (box ...)
	;where it stands at 0, looking along z, 0.75 m high to its back
	(defq between (lambda (x0 x1 y0 y1 z0 z1 skin) (box-between (n2d x0) (n2d x1) (n2d y0) (n2d y1) (n2d z0) (n2d z1) skin)))
	(cat (list
			(between -0.2 0.2 0.5 0.75 -0.42 0.42 +skin_coat)
			(between -0.13 0.13 0.62 0.86 0.42 0.7 +skin_steel)
			(between -0.09 0.09 0.7 0.78 0.7 0.73 +skin_stripe))
		(apply (const cat) (map (lambda ((x z))
				(list (between (- x 0.055) (+ x 0.055) 0.3 0.6 (- z 0.08) (+ z 0.08) +skin_coat)
					(between (- x 0.04) (+ x 0.04) 0.0 0.3 (- z 0.05) (+ z 0.05) +skin_steel)))
			'((-0.26 -0.32) (0.26 -0.32) (-0.26 0.32) (0.26 0.32))))))

;module
(export-symbols '(plain-boxes))
(env-pop)
