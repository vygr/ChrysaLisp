;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What is in front of the black hole bomb, a pixel shader, (front-draws):
; its alpha how well in front, 1 so far from the eye or nearer, falling
; to 0 as far as the bomb's bend is whole, so a hull that goes from one to
; the other is bent more along it, with no line across it where it begins.
; Its vertex shaders are those of the maps of the shade, whose cast_depth is, by a lens
; of the eye's, how far from the eye it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far off what is not bent goes, and where what is bent whole begins
(definput :float whole_front whole_bent)

(defvarying :float cast_depth)

(defun main :vec4 (:vec2 frag)
	(defq k (clamp (/ (- whole_bent cast_depth) (- whole_bent whole_front)) 0.0 1.0))
	(vec4 0.0 0.0 0.0 (* k k (- 3.0 (* 2.0 k)))))
