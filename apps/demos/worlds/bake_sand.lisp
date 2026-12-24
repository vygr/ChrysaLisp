;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the sand of its beach, made once and kept as a picture,
; data/sand.cpm, that ./sand.shader reads, by ./sand_bake.shader. Run it
; after a change to that:
;
;	lisp -r (import {apps/demos/worlds/bake_sand.lisp})
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

(defq +size 1024)

(time-it "sand baked" (sheet-bake "apps/demos/worlds/data/sand.cpm" +size +size "apps/demos/worlds/sand_bake.shader" (list (list 'many (const (n2d 18))))))
