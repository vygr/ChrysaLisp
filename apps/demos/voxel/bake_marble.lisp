;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the veins of its polished stones, made once and kept:
; data/marble.cpm, by ./marble_bake.shader, that the frame's shader reads
; filtered, ./lit.shader. Run it after a change to that:
;
;	lisp -r (import "apps/demos/voxel/bake_marble.lisp")
;
; Drawn by the shader in this task, by the nodes' native code.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

;where it goes, the shader, and how many pixels across it is
(defq +data "apps/demos/voxel/data/" +shader "apps/demos/voxel/marble_bake.shader" +size 512)

(time-it "marble baked" (sheet-bake (cat +data "marble.cpm") +size +size +shader '()))
