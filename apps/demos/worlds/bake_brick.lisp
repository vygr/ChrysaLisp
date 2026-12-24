;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the bricks of its street, made once and kept as a picture,
; data/brick.cpm, that ./brick.shader reads, by ./brick_bake.shader. Run it
; after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_brick.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(defq +size 1024)

(time-it "brick baked" (sheet-bake "apps/demos/worlds/data/brick.cpm" +size +size "apps/demos/worlds/brick_bake.shader" '()))
