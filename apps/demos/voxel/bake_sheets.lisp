;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the sheets laid on what its worlds are of, made once and kept: the
; veins of polished stone, bricks and slabs of concrete, a road's grain and a wood's.
; data/<sheet>.cpm by ./<sheet>_bake.shader, that the frame's shader reads
; filtered, ./lit.shader. Run it after a change to one of those:
;
;	lisp -r (import "apps/demos/voxel/bake_sheets.lisp")
;
; Drawn by the shaders in this task, by the nodes' native code.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")

;where they are, the sheets, and how many pixels across one is
(defq +root "apps/demos/voxel/" *sheets* '("marble" "walls" "road" "wood") +size 512)

(each (lambda (sheet)
	(time-it (cat sheet " baked") (sheet-bake (cat +root "data/" sheet ".cpm") +size +size (cat +root sheet "_bake.shader") '()))) *sheets*)
