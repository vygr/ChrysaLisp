;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what is written on the view, a pixel shader for ./over_vertex.shader:
; a canvas the size of the view, its panel and its words, ./app_impl.lisp's,
; nothing where it is clear. show is how much of it there is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture over)
(definput :float show)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	(defq c (texture over (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))))
	(vec4 (:xyz c) (* (:w c) show)))
