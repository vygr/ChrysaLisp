;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the flags and the granite of its ring of stones, made once and
; kept as pictures, data/flags.cpm and data/granite.cpm, that ./stone.shader
; reads, by ./stone_bake.shader. Run it after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_stone.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(each (lambda ((file size flags))
		(time-it (cat file " baked") (sheet-bake (cat "apps/demos/worlds/data/" file ".cpm") size size "apps/demos/worlds/stone_bake.shader"
			(list (list 'many +double_7) (list 'flags (n2d flags))))))
	'(("flags" 1024 1) ("granite" 512 0)))
