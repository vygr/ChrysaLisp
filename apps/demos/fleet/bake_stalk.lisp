;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a face of the beanstalk, made once and kept: ./stalk_bake.shader,
; as two pictures the stalk's pixel shader reads, filtered,
; ./stalk_mesh.shader: the bump, data/stalk_bump.cpm, and the paint,
; data/stalk_paint.cpm. Run it after a change to the face:
;
;	lisp -r (import "apps/demos/fleet/bake_stalk.lisp")
;
; Drawn by the shader in this task, a pixel at a time, by the nodes'
; native code, as an app with no GPU draws a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/sheet.inc")
(import "lib/gpu/kinds.inc")

;where they go, the shader, and how many pixels across and along the
;face, 20 m by 40 m, 2.5 cm a pixel
(defq +data "apps/demos/fleet/data/" +shader "apps/demos/fleet/stalk_bake.shader"
	+wide 512 +long 1024)

(defun bake (which file)
	; (bake which file) -> canvas
	;the face, which a +sheet, its bump or its paint, saved to file
	(sheet-bake (cat +data file) +wide +long +shader
		(list (list 'which (n2d which)) (list 'pixels (const (doubles (n2d +wide) (n2d +long)))))))

(time-it "stalk bump baked" (bake +sheet_bump "stalk_bump.cpm"))
(time-it "stalk paint baked" (bake +sheet_paint "stalk_paint.cpm"))
