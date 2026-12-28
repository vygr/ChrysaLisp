;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the sheet of the station's panels, made once and kept: the
; sixteen designs of a plate Trench's station has, four by four,
; lib/gpu/shaders/panels_bake.shader, pristine, no scratches, as the
; bump the station's pixel shader reads, filtered, ./station_lit.shader:
; data/hull_bump.cpm, its paint its own. Run it after a change to the
; designs:
;
;	lisp -r (import "apps/demos/fleet/bake_hull.lisp")
;
; Drawn by the shader in this task, a pixel at a time, by the nodes'
; native code, as an app with no GPU draws a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")
(import "lib/gpu/kinds.inc")

;where it goes, the shader, how many pixels across the sheet, four
;designs across
(defq +data "apps/demos/fleet/data/" +shader "lib/gpu/shaders/panels_bake.shader"
	+size 1024 +tiles 4)

(time-it "hull bump baked"
	;the sheet's bump, unworn
	(sheet-bake (cat +data "hull_bump.cpm") +size +size +shader
		(list (list 'which (n2d +sheet_bump)) (list 'design_pixels (const (n2d (/ +size +tiles)))) (list 'wear +double_0))))
