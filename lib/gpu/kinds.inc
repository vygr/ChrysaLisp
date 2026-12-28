;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The kinds that lib/gpu's Lisp gives and its shaders ask for, names only.
; ./particles.inc and what bakes a sheet of panels import it, and
; ./shaders/particle_vertex.shader, its reversed one, ./shaders/panels_bake.shader
; and what draws a particle.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a particle's shape, its mesh's form: a shard that tumbles, a streak along
;its way, a speck, a disc of exhaust and a puff
(enums +particle 0
	(enum shard streak speck disc puff))

;what a sheet of a surface is baked for: its bump, the slope and the shine
;of it, or its paint
(enums +sheet 0
	(enum bump paint))
