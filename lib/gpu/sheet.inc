;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A sheet made once by a pixel shader and kept as a picture, a texture's
; bump or its paint, a map of the sky, for what makes an app's data,
; apps/demos/trench/bake_panels.lisp say. Drawn in the task that asks, a
; pixel at a time by the shader's native code, as an app with no GPU
; draws a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "././image/cpm.inc")
(import "./render_farm.inc")
(import "./shapes.inc")

(defun sheet-bake (file wide high pixel vals &optional pictures)
	; (sheet-bake file wide high pixel vals [pictures]) -> canvas
	;all of a sheet wide by high pixels by a pixel shader, given its
	;inputs, ((name val) ...), and the pictures it reads, saved to a file
	(defq out (Canvas wide high) render (Render-tris out "lib/gpu/shaders/sky_vertex.shader" pixel))
	(def render :clear +argb_black :began (pii-time))
	(. render :mesh 0 (sky-verts))
	(. render :here (list (list 0 '() vals (ifn pictures '()))))
	(canvas-save out file 24 :nil :t))
