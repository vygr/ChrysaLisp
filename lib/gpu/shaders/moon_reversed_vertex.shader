;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The moon, a vertex shader, for moon_lit.shader, in a frame whose
; depth is reversed, (defreversed), as moon_vertex.shader.
;
; A vertex is where it is on a ball of radius 1, and where on the map
; of the moon that place is. It is placed by the matrix of the moon,
; how it is turned, how big and where in the sky, and then by that of
; the view. A ball's normal at a place is the place, so the pixel
; shader is handed which way the surface is turned from it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defreversed)

;how the moon is turned and where it is, and how the world is seen
(definput :mat4 model spin lens)

(defattr :vec3 position)
(defattr :vec2 coord)

;where on the map, across and down, 0 to 1
(defvarying :vec2 uv)
;the normal, turned as the moon is
(defvarying :vec3 facing)

(defglobal both (* lens model))

(defun main :vec4 ()
	(setq uv coord
		facing (* spin position))
	(* both (vec4 position 1.0)))
