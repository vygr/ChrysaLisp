;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A level, a vertex shader, for level_lit.shader.
;
; A vertex of a wall, a floor or a ceiling, of bake.inc: where it is in
; the world, where it is in its picture's box of the atlas, the box,
; how lit its sector is, whether it is of the sky, how many pictures
; its box is of in turn, how dark its light goes and how, and how fast
; a wall's texture slides along it. All of it is handed on as it is,
; and where it is placed by the lens.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how the world is seen
(definput :mat4 lens)

(defattr :vec3 position)
(defattr :vec2 uv)
(defattr :vec4 box)
(defattr :float light kind anim dim effect scroll)

(defvarying :vec3 place)
(defvarying :vec2 at)
(defvarying :vec4 frame)
(defvarying :float lit sky frames dark fx slide clip)

(defun main :vec4 ()
	(setq place position at uv frame box lit light sky kind frames anim dark dim fx effect slide scroll clip 0.0)
	(* lens (vec4 position 1.0)))
