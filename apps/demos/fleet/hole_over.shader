;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The black hole bomb, a pixel shader, drawn over the frame once that is
; bent round it, hole_frame.shader, and hidden by what is well in front of
; it, that picture's front. As hole.shader is, but for that.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hole_look.shader")

;seen through, drawn after what is not
(defseen)

;what is well in front, (front-draws), its alpha 1 where there is any,
;and its red where there is a shot
(deftexture front)

;the frame's size, pixels
(definput :vec2 frame_pixels)

;how far out the square goes, of its own size, how hot it is, 1 to 0, its
;clock, seconds, and how far out the bent ring is, of its size
(definput :float half heat clock bent)

;where on the square, across -1 to 1, along 0 to -1
(defvarying :vec3 place facing local)

(defun hides :float (:vec2 at)
	;is what is at a place in the picture front to hide it, or a shot
	(defq c (texture front at))
	(max (:w c) (:x c)))

(defun hidden :float (:vec2 at)
	;how much of what is round a place hides it, so its edge is soft
	(defq p (/ (vec2 1.0) frame_pixels))
	(* 0.25 (+ (hides (+ at (* p (vec2 -0.75 -0.25)))) (hides (+ at (* p (vec2 0.25 -0.75))))
		(hides (+ at (* p (vec2 0.75 0.25)))) (hides (+ at (* p (vec2 -0.25 0.75)))))))

(defun main :vec4 (:vec2 frag)
	;where the pixel is in a picture, y down in that, up in frag
	(defq c (hole_look local half heat clock bent) uv (/ frag frame_pixels))
	(vec4 (:xyz c) (* (:w c) (- 1.0 (hidden (vec2 (:x uv) (- 1.0 (:y uv))))))))
