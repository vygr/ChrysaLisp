;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the gravel and the leaves of its garden, made once and kept as
; pictures, data/gravel.cpm and data/leaves.cpm, that ./gravel.shader
; reads, by ./gravel_bake.shader. Run it after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_gravel.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(each (lambda ((file size many leafy))
		(time-it (cat file " baked") (sheet-bake (cat "apps/demos/worlds/data/" file ".cpm") size size "apps/demos/worlds/gravel_bake.shader"
			(list (list 'many (n2d many)) (list 'leafy (n2d leafy))))))
	'(("gravel" 1024 44 0) ("leaves" 512 28 1)))
