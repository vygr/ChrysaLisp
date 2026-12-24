;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the wood of its wooden box, made once and kept as a picture,
; data/wood.cpm, that ./wood.shader reads, by ./wood_bake.shader. Run it
; after a change to that:
;
;	lisp -r (import "apps/demos/worlds/bake_wood.lisp")
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(defq +size 1024)

(time-it "wood baked" (sheet-bake "apps/demos/worlds/data/wood.cpm" +size +size "apps/demos/worlds/wood_bake.shader" '()))
