;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The kinds that Loom's Lisp gives its vertices and its shaders ask for, by the
; one name each: ./bake.inc and ./app_impl.lisp give them, ./sprite_vertex.shader
; gives a thing's, and ./level_lit.shader asks, by
; lib/gpu/shaders/kind.shader. Names only.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what a vertex is of, a surface or the sky
(enums +vertex_kind 0
	(enum surface sky))

;how a sector's light goes: not at all, now and then dark, a blink, a quick one
;or a slow one, or a glow up and down
(enums +effect 0
	(enum none flicker)
	(group blink (enum quick slow))
	(enum glow))
;and of a thing, a spectre's shadow, past all of a sector's
(defq +effect_shadow 9)
