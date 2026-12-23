;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The whole frame bent round the black hole bomb, a pixel shader, of
; sky_reversed_vertex.shader's square over all of it: the mean of its
; sub-frames, as lib/gpu/shaders/frames_mean.shader is, each read where the
; way out at a pixel is bent to, hole_bend.shader, so the ships, the
; station, what is adrift, the planet and the sky are bent alike, whatever
; is behind it and what it is in. What is well in front of it is not, the
; picture front has that, nor is it seen bent: a pixel whose way is bent to
; it is as it was. (sub-frames-frame) draws it, its over.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hole_bend.shader")

(deftexture frame_a)
(deftexture frame_b)
(deftexture frame_c)
(deftexture frame_d)
(deftexture front)

;1 for a sub-frame counted, else 0
(definput :float second third fourth)
;the eye's ways, how wide and high the frame is at a distance of 1, and
;the bomb, the way to it and how wide its ring is seen
(definput :vec3 forward right up)
(definput :vec2 spread)
(definput :vec4 hole)

(defvarying :vec2 screen)

(defun folded :float (:float x)
	;a place off the picture, one as far in from that edge of it
	(- 1.0 (abs (- 1.0 (- x (* 2.0 (floor (* x 0.5))))))))

(defun main :vec4 (:vec2 frag)
	;the place in a picture of the place on the screen, y down in a picture
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		d (hole_bend (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up))) hole)
		ahead (max (dot d forward) 0.05)
		x (/ (dot d right) (* ahead (:x spread))) y (/ (dot d up) (* ahead (:y spread)))
		bent (vec2 (folded (+ 0.5 (* 0.5 x))) (folded (- 0.5 (* 0.5 y))))
		at (if (> (max (:w (texture front uv)) (:w (texture front bent))) 0.5) uv bent))
	(defq m (/ (+ (texture frame_a at) (* (texture frame_b at) second)
			(* (texture frame_c at) third) (* (texture frame_d at) fourth))
		(+ 1.0 second third fourth)))
	(vec4 (/ (:xyz m) (max (:w m) 0.004)) (:w m)))
