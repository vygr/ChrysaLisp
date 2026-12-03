;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The mean of two, three or four sub-frames, a pixel shader, of
; sky_vertex.shader's square over all of the frame. Each sub-frame is a
; pass of the frame drawn into a picture, its view moved a part of a
; pixel its own way, so an edge is caught at as many places across a
; pixel: their mean is the frame, its edges smoothed. third and fourth
; are 1 for a picture counted, 0 for one read but not counted.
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
	(vec4 (/ (+ (:xyz (texture frame_a uv)) (:xyz (texture frame_b uv))
			(* (:xyz (texture frame_c uv)) third) (* (:xyz (texture frame_d uv)) fourth))
		(+ 2.0 third fourth)) 1.0))
