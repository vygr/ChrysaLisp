;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; For tests/lib/gpu/render_jitter.lisp: a pass's picture as it is, each pixel
; of it at the pixel of the frame that is where it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture pic)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(texture pic (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))))
