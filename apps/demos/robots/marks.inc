;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the names of what is made of what in Robots, that its Lisp gives a corner of
; a mesh and its pixel shaders tell apart. ./course.inc and ./robot_lit.shader
; import it for a +skin, ./looks.inc and ./droid_lit.shader for a +hide
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what a box is made of
(enums +skin 0
	(enum deck steel stripe stone ground earth pole glow)
	;the colours of a side, as the +side goes, and a charge pack's
	(enum ours theirs charge))

;what a face of the crew is made of: its paint, its second, bare metal,
;rubber, a piston's rod, its eye, hazard stripes, a lamp, stencilled black, and
;the lamp of a beacon
(enums +hide 0
	(enum coat pale steel rubber chrome eye stripe lamp stencil beacon))
