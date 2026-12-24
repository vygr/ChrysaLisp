;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the steel of its tool drawer, made once and kept as a picture,
; data/steel.cpm, that ./steel.shader reads, by ./steel_bake.shader. Run it
; after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_steel.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(defq +size 1024)

(time-it "steel baked" (sheet-bake "apps/demos/worlds/data/steel.cpm" +size +size "apps/demos/worlds/steel_bake.shader" '()))
