;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What of a frame is no edge, a pixel shader: a pixel like the four by it
; is as it was, and what is by an edge is left out, for ./lit.shader to
; send more rays through, drawn after this and as far off, so hidden by it.
; Were lit.shader to ask it, each block of pixels a GPU has in hand would
; wait for the one of them that is an edge.
;
; It is the light that is looked at, so the edges of a shade, of what is in
; a mirror and of a pattern are edges too. What is thinner than a pixel,
; and was met by no ray there, is not found.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture frame)

;how unlike two pixels are that have an edge between them, and how big a pixel is of the
;frame, 0 to 1 across it
(definput :float edge_least)
(definput :vec2 pixel)

(defvarying :vec2 screen)

;how unlike a place in the frame is, as the eye has it
(defun unlike :float (:vec2 uv :vec3 here)
	(abs (dot (- (:xyz (texture frame uv)) here) (vec3 0.3 0.59 0.11))))

(defun main :vec4 (:vec2 frag)
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen)))) across (vec2 (:x pixel) 0.0) down (vec2 0.0 (:y pixel))
		here (:xyz (texture frame uv)))
	(if (< (max (max (unlike (- uv across) here) (unlike (+ uv across) here)) (max (unlike (- uv down) here) (unlike (+ uv down) here))) edge_least)
		(vec4 here 1.0) (vec4 0.0)))
