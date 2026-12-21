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

(import "gui/lisp.inc")
(import "lib/image/cpm.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")

;where they go, the shader, and how many pixels across the sheet, four
;designs across
(defq +data "apps/demos/trench/data/" +shader "lib/gpu/shaders/panels_bake.shader"
	+size 1024 +tiles 4)

(defun bake (which file size)
	; (bake which file size) -> :t
	;the sheet, which 0 the bump and 1 the paint, size pixels across, saved
	;to file
	(defq out (Canvas size size)
		render (Render-tris out "lib/gpu/shaders/sky_vertex.shader" +shader))
	(def render :clear +argb_black :began (pii-time))
	(. render :mesh 0 (sky-verts))
	(. render :here (list (list 0 '()
		(list (list 'which (n2d which)) (list 'design_pixels (n2d (/ size +tiles)))) '())))
	(defq stream (file-stream (cat +data file) +file_open_write))
	(CPM-save out stream 24 :nil :t)
	(stream-flush stream)
	:t)

(time-it "panel bump baked" (bake 0 "panel_bump.cpm" +size))
(time-it "panel paint baked" (bake 1 "panel_paint.cpm" +size))
