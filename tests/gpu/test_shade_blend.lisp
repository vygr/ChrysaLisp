(report-header "GPU: shades, (defblend :shade) and :darken, those that overlap one shade")

(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")

(defun sb-pixels (canvas size)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 0)
	(slice (read-blk stream 1000000) 0 (* size size 4)))

(defun sb-green (pixels x y size)
	(logand (>> (get-uint pixels (* 4 (+ (* y size) x))) 8) 0xff))

(defun sb-quad (x0 x1)
	;two triangles from x0 to x1 across, all the way up, corners of 2
	(floats (n2f x0) +float_-1 (n2f x1) +float_-1 (n2f x1) +float_1
		(n2f x0) +float_-1 (n2f x1) +float_1 (n2f x0) +float_1))

;a grey frame at the far end of the depth, two shades of half nearer,
;the left one over the left 0.65 and the right one over the right 0.65
;and nearer still, so they overlap in the middle, one in front of the
;other, and the shades laid on it. Drawn as anything else is, over what
;is there, the right one would darken the middle again, and at one depth
;the left would hide it there
(defq sb_size 64 sb_grey '("lib/gpu/shaders/sky_vertex.shader" "tests/gpu/test_flat.shader")
	sb_shade '("lib/gpu/shaders/frame_vertex.shader" "tests/gpu/test_shade.shader")
	sb_near '("tests/gpu/test_near_vertex.shader" "tests/gpu/test_shade.shader")
	sb_darken '("lib/gpu/shaders/frame_vertex.shader" "lib/gpu/shaders/darken.shader")
	sb_draws (list (list 0 '() '((tint (0.8 0.8 0.8))) '() sb_grey)
		(list 1 '() '((dark 0.5)) '() sb_shade)
		(list 2 '() '((dark 0.5)) '() sb_near)
		(list 3 '() '() '() sb_darken)))

(defun sb-render (canvas)
	(defq render (Render-tris canvas (first sb_shade) (second sb_shade)))
	(def render :clear +argb_black)
	(. render :mesh 0 (sky-verts) (first sb_grey))
	(. render :mesh 1 (sb-quad -1.0 0.3) (first sb_shade))
	(. render :mesh 2 (sb-quad -0.3 1.0) (first sb_near))
	(. render :mesh 3 (sky-verts) (first sb_darken))
	render)

(defun sb-check (pixels how)
	;0.8 grey is 204; half shade 102; the two over each other one shade too
	(defq left (sb-green pixels 4 32 sb_size) mid (sb-green pixels 32 32 sb_size) right (sb-green pixels 60 32 sb_size))
	(assert-true (cat how ": a shade darkens what is under it by its darkness")
		(and (< 90 left 115) (< 90 right 115)))
	(assert-true (cat how ": two that overlap are one shade, not darker")
		(< (abs (- mid left)) 8)))

(defun sb-until (render)
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (find (get :how render) '(:gpu :gpu_copy)) (> (- (pii-time) t0) 120000000))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. render :read select 0))
		(when idx
			(unless (. render :busy) (. render :frame sb_draws))
			(. render :tick)))
	(find (get :how render) '(:gpu :gpu_copy)))

(defq sb_canvas (canvas-shared sb_size sb_size 1))
(cond
	((not sb_canvas) (test-skip "shades" "this host has no shared memory"))
	(:t ;by the CPU, in this task
		(defq sb_here (sb-render sb_canvas))
		(def sb_here :no_farm :t)
		(. sb_here :mode :cpu)
		(assert-eq "a frame in this task is drawn at once" :t (. sb_here :frame sb_draws))
		(sb-check (sb-pixels sb_canvas sb_size) "the CPU")
		(. sb_here :close)
		;by the GPU
		(defq sb_gpu_canvas (canvas-shared sb_size sb_size 1) sb_gpu (sb-render sb_gpu_canvas))
		(cond
			((= (gpu-format) 0) (test-skip "the GPU's shades" "this host has no GPU"))
			((not (sb-until sb_gpu)) (assert-eq "the GPU draws a frame" :gpu (get :how sb_gpu)))
			((eql (get :how sb_gpu) :gpu) (test-skip "the GPU's shades" "drawn straight into the texture"))
			(:t (sb-check (sb-pixels sb_gpu_canvas sb_size) "the GPU")))
		(. sb_gpu :close)))
