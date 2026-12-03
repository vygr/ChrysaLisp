;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The mean of two, three or four sub-frames, a pixel shader, of
; sky_vertex.shader's square over all of the frame. Each sub-frame is a
; pass of the frame drawn into a picture, its view moved a part of a
; pixel its own way, so an edge is caught at as many places across a
; pixel: their mean is the frame, its edges smoothed. third and fourth
; are 1 for a picture counted, 0 for one read but not counted. The
; mean is of the colour and of how much there is of it, so what is see
; through stays so, and where nothing was drawn the app's backdrop shows.
; Each is read at the very pixel this one is, the middle of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture frame_a)
(deftexture frame_b)
(deftexture frame_c)
(deftexture frame_d)

(definput :float third fourth)

(defvarying :vec2 screen)

(defun main :vec4 (:vec2 frag)
	;the place in a picture of the place on the screen, y down in a picture
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))))
	;all four of each, the colour and how much there is of it. Each picture
	;has its colour times its alpha, as a pixel shader leaves it, and so
	;does the mean; it leaves as each pixel shader's colour does, its
	;alpha multiplied in, so it is given as it was before that. Where no
	;sub-frame drew, none of it is drawn, the app's backdrop seen through
	(defq m (/ (+ (texture frame_a uv) (texture frame_b uv)
			(* (texture frame_c uv) third) (* (texture frame_d uv) fourth))
		(+ 2.0 third fourth)))
	(vec4 (/ (:xyz m) (max (:w m) 0.004)) (:w m)))
