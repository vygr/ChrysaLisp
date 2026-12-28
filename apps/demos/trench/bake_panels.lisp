;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the sheet of the station's plates, made once and kept: sixteen
; designs of a plate, four by four, lib/gpu/shaders/panels_bake.shader,
; as two pictures the trench's pixel shader reads, filtered,
; ./trench_lit.shader: the bump, data/panel_bump.cpm, and the paint,
; data/panel_paint.cpm. Run it after a change to the designs:
;
;	lisp -r (import "apps/demos/trench/bake_panels.lisp")
;
; Drawn by the shader in this task, a pixel at a time, by the nodes'
; native code, as an app with no GPU draws a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")
(import "lib/gpu/kinds.inc")

;where they go, the shader, and how many pixels across the sheet, four
;designs across
(defq +data "apps/demos/trench/data/" +shader "lib/gpu/shaders/panels_bake.shader"
	+size 1024 +tiles 4)

(defun bake (which file)
	; (bake which file) -> canvas
	;the sheet, which a +sheet, its bump or its paint, saved to file
	(sheet-bake (cat +data file) +size +size +shader
		(list (list 'which (n2d which)) (list 'design_pixels (const (n2d (/ +size +tiles)))))))

(time-it "panel bump baked" (bake +sheet_bump "panel_bump.cpm"))
(time-it "panel paint baked" (bake +sheet_paint "panel_paint.cpm"))
