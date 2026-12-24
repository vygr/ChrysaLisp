;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the tiles of its kitchen, made once and kept as a picture,
; data/kitchen.cpm, that ./kitchen.shader reads, by ./kitchen_bake.shader.
; Run it after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_kitchen.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(defq +size 1024)

(time-it "kitchen baked" (sheet-bake "apps/demos/worlds/data/kitchen.cpm" +size +size "apps/demos/worlds/kitchen_bake.shader" '()))
