;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A thing of a level, a vertex shader, for level_lit.shader.
;
; A thing is a picture stood up facing the eye, upright, as the game drew
; them: an instance each of the one square, its corners 0 to 1 across and
; down. Its own: where it stands, spot, its picture's shape, how far its
; place is from the picture's left and below its top, and its width and
; height, its box of the atlas, and how lit and whether it is turned
; over, the picture of the other side of it, 2 more of a spectre's, a
; shadow. Handed on as a level's
; vertex hands on its own, so the level's pixel shader draws it, but
; clipped to its picture, not repeated, clip.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/games/loom/kinds.inc")

;how the world is seen, and the eye's right, along the ground
(definput :mat4 lens)
(definput :vec3 right)

(defattr :vec2 corner)

(definstance :vec3 spot)
(definstance :vec4 shape box)
(definstance :vec2 look)

(defvarying :vec3 place)
(defvarying :vec2 at)
(defvarying :vec4 frame)
(defvarying :float lit sky frames dark fx slide clip)

(defun main :vec4 ()
	(defq across (* (:x corner) (:z shape)) down (* (:y corner) (:w shape))
		shadow (floor (* (:y look) 0.5)) flip (- (:y look) (* shadow 2.0)))
	(setq place (+ spot (* right (- across (:x shape))) (vec3 0.0 (- (:y shape) down) 0.0))
		at (vec2 down (mix across (- (:z shape) across) flip))
		frame box lit (:x look) sky (float +vertex_kind_surface) frames 1.0 dark (:x look) fx (* shadow (float +effect_shadow)) slide 0.0 clip 1.0)
	(* lens (vec4 place 1.0)))
