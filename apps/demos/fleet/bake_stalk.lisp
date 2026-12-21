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

(import "gui/lisp.inc")
(import "lib/image/cpm.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")

;where they go, the shader, and how many pixels across and along the
;face, 20 m by 40 m, 2.5 cm a pixel
(defq +data "apps/demos/fleet/data/" +shader "apps/demos/fleet/stalk_bake.shader"
	+wide 512 +long 1024)

(defun bake (which file)
	; (bake which file) -> :t
	;the face, which 0 the bump and 1 the paint, saved to file
	(defq out (Canvas +wide +long)
		render (Render-tris out "lib/gpu/shaders/sky_vertex.shader" +shader))
	(def render :clear +argb_black :began (pii-time))
	(. render :mesh 0 (sky-verts))
	(. render :here (list (list 0 '()
		(list (list 'which (n2d which)) (list 'pixels (doubles (n2d +wide) (n2d +long)))) '())))
	(defq stream (file-stream (cat +data file) +file_open_write))
	(CPM-save out stream 24 :nil :t)
	(stream-flush stream)
	:t)

(time-it "stalk bump baked" (bake 0 "stalk_bump.cpm"))
(time-it "stalk paint baked" (bake 1 "stalk_paint.cpm"))
