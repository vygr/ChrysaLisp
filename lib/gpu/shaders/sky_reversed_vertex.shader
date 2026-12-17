;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sky, a vertex shader, for a pixel shader of a sky, in a frame
; whose depth is reversed, (defreversed).
;
; Two triangles over all of the frame, as sky_vertex.shader, at the far
; end of the reversed depth, just over the 0 it starts at, the least a
; shader's number is over 0, 1 / 65536, so whatever else is drawn is in
; front of them: with the near plane 1 m off and the far 9 km, all
; nearer than some 7.9 km. Each corner is handed on, the pixel shader makes the way it
; looks from it. (sky-verts), lib/gpu/shapes.inc, is the mesh.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)
(defattr :vec2 corner)

(defvarying :vec2 screen)

(defun main :vec4 ()
	(setq screen corner)
	(vec4 (:x corner) (:y corner) (/ 1.0 65536.0) 1.0))
