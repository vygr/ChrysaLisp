;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees' shade on the land, a pixel shader. It goes with
; shade_vertex.shader.
;
; A shade over what is drawn under it, drawn after it into the frame's
; alpha, the darkest of the shades over a pixel kept, (defblend :shade),
; and laid on the frame by darken.shader, so shades that overlap are one:
; round in its strip, as dark as the sun is strong in its middle,
; feathering out to none at its edge, none past it, gone further off, and none seen from
; under what it lies on.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how dark a shade is in its middle, the sun's light it keeps from the land
(definput strength :float)

(defvarying on :vec2)
(defvarying fade :float)
(defvarying seen :float)

(defblend :shade)

(defun main :vec4 ((frag :vec2))
	;how much of the way to its edge it is in, squared, so it feathers out
	(defq r (max 0.0 (- 1.0 (dot on on))))
	(vec4 0.0 0.0 0.0 (* strength r r (- 1.0 fade) seen)))
