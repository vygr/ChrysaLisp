;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space's sky, made once and kept: data/sky.cpm, the one map of all of the
; sky the app reads, the nebula, the Pillars and the stars, all of it,
; sky_bake.shader. The stars are drawn here, at
; random, stars.inc, so a bake is new stars. Run it after the nebula's
; bake, or a change to where the Pillars are, sky.inc:
;
;	lisp -r (import "apps/demos/space/bake_sky.lisp")
;
; Drawn by the shader in this task, a pixel of the map at a time, by the
; nodes' native code, as an app with no GPU draws a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "lib/image/cpm.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")
(import "apps/demos/space/sky.inc")
(import "apps/demos/space/stars.inc")

(defq +data "apps/demos/space/data/" +out "apps/demos/space/data/sky.cpm")

(defun size-of (canvas)
	(apply (const doubles) (map (const n2d) (. canvas :pref_size))))

(defun bake ()
	; (bake) -> :t
	(defq nebula (canvas-load (cat +data "nebula.cpm") +load_flag_noswap)
		pillars (canvas-load (cat +data "pillars.cpm") +load_flag_noswap)
		stars (stars-draw))
	;the map the stars' size, so a pixel of it is a pixel of them
	(bind '(w h) (. stars :pref_size))
	(defq out (Canvas w h 1)
		render (Render-tris out "lib/gpu/shaders/sky_vertex.shader" "apps/demos/space/sky_bake.shader"))
	(def render :clear +argb_black :began (pii-time))
	(. render :mesh 0 (sky-verts))
	(. render :here (list (list 0 '()
		(list (list 'pillars_at pillars_at) (list 'pillars_across pillars_across)
			(list 'pillars_up pillars_up) (list 'pillars_size pillars_size)
			(list 'nebula_pixels (size-of nebula)) (list 'stars_pixels (size-of stars))
			(list 'pillars_pixels (size-of pillars)))
		(list nebula stars pillars))))
	(defq stream (file-stream +out +file_open_write))
	(CPM-save out stream 24 :nil :t)
	(stream-flush stream)
	:t)

(time-it "space sky baked" (bake))
