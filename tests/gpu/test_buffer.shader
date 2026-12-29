;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A pixel shader that reads buffers, for lib/gpu/shader_buffer.lisp, with
; frame_vertex.shader: a frame of squares, each a place in a grid that
; says where its colour is in a pool, dimmed by its row, and its blue
; from a picture, so there is one of those before the buffers.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftexture pic)

(defbuffer grid :int :read)
(defbuffer pool :int :read)
(defbuffer dims :float :read)

;how big a square is, pixels, and how many go across the frame
(definput :int square 1)
(definput :int across 1)

(defun channel :float (:int argb :int at)
	(/ (float (logand (>> argb at) 0xff)) 255.0))

(defun main :vec4 (:vec2 frag)
	(defq row (/ (int (:y frag)) square) at (elem-get grid (+ (* row across) (/ (int (:x frag)) square)))
		c (vec3 0.0))
	;a square that says nowhere is black, no place in the pool is read
	(if (>= at 0)
		(setq c (vec3 (channel (elem-get pool at) 16) (channel (elem-get pool at) 8) (:z (texture pic (vec2 0.25 0.25))))))
	(vec4 (* c (elem-get dims row)) 1.0))
