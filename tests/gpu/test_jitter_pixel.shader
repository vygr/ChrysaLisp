;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; For tests/lib/gpu/render_jitter.lisp: the jitter of the frame as a colour,
; half and as much more as it is, red across and green up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun main :vec4 (:vec2 frag)
	(defq moved (jitter))
	(vec4 (+ 0.5 (:x moved)) (+ 0.5 (:y moved)) 0.0 1.0))
