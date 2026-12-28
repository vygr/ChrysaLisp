(report-header "GPU: a picture read filtered, (deftexture name :mip), by the CPU and by the GPU")

(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")

;a frame of 96 by 96, all of it a picture of 2 by 2, its left column black
;and its right white, read filtered: across the middle half of the frame a
;ramp from black to white, where the frame's pixels fall between the
;picture's middles, and the outer quarters going round to the other column
(defq mp_size 96 mp_vfile "lib/gpu/shaders/frame_vertex.shader" mp_pfile "tests/gpu/test_mip.shader"
	mp_quad (apply (const floats) (map (const n2f) '(-1.0 -1.0 1.0 -1.0 1.0 1.0 -1.0 -1.0 1.0 1.0 -1.0 1.0)))
	mp_pic (canvas-shared 2 2 1))

(defun mp-pixels (canvas)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* mp_size mp_size 4)))

(defun mp-green (pixels x)
	;the green of a pixel of the middle row
	(logand (>> (get-uint pixels (* 4 (+ (* (/ mp_size 2) mp_size) x))) 8) 0xff))

(defun mp-ramp? (pixels)
	; (mp-ramp? pixels) -> :t | :nil
	;black at a quarter across, white at three quarters, grey half way, and
	;never darker from one pixel to the next between
	(and (< (mp-green pixels 24) 8) (> (mp-green pixels 72) 247) (< 110 (mp-green pixels 48) 145)
		(every (# (<= (mp-green pixels %0) (mp-green pixels (inc %0)))) (map! (const !) '() 24 72))))

(defun mp-render (canvas)
	(defq render (Render-tris canvas mp_vfile mp_pfile :none))
	(def render :clear +argb_black)
	(. render :mesh 0 mp_quad)
	render)

(defq mp_draws (list (list 0 '() '((size (96.0 96.0))) (list mp_pic))))

(defun mp-until (render hows)
	;frames, as an app gives them, till one is drawn one of those ways,
	;however long that takes: the GPU has its shaders made first
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (find (get :how render) hows) (> (- (pii-time) t0) (const (* 120 +second))))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. render :read select 0))
		(when idx
			(unless (. render :busy) (. render :frame mp_draws))
			(. render :tick)))
	(find (get :how render) hows))

(cond
	((not mp_pic) (test-skip "a picture read filtered" "this host has no shared memory"))
	(:t (.-> mp_pic (:set_color +argb_black) (:plot 0 0) (:plot 0 1) (:set_color +argb_white) (:plot 1 0) (:plot 1 1))
		;by the CPU, in this task
		(defq mp_here_canvas (canvas-shared mp_size mp_size 1) mp_here (mp-render mp_here_canvas))
		(def mp_here :no_farm :t)
		(. mp_here :mode :cpu)
		(assert-eq "a frame in this task is drawn at once" :t (. mp_here :frame mp_draws))
		(defq mp_here_pixels (mp-pixels mp_here_canvas))
		(assert-true "the CPU blends the picture's pixels, a ramp of black to white" (mp-ramp? mp_here_pixels))
		(assert-true "and goes round at the edge, grey again at the left" (< 40 (mp-green mp_here_pixels 0) 215))
		(. mp_here :close)
		;by the GPU, its sampler filtered and the picture with its copies each
		;half the size, as near the CPU's as a GPU's weights are
		(defq mp_gpu_canvas (canvas-shared mp_size mp_size 1) mp_gpu (mp-render mp_gpu_canvas))
		(cond
			((= (gpu-format) +gpu_code_none) (test-skip "the GPU's filtered picture" "this host has no GPU"))
			((not (mp-until mp_gpu '(:gpu :gpu_copy)))
				(assert-eq "the GPU draws a frame" :gpu (get :how mp_gpu)))
			((eql (get :how mp_gpu) :gpu)
				(test-skip "the GPU's filtered picture" "drawn straight into the texture, on the GUI's node"))
			(:t (defq mp_gpu_pixels (mp-pixels mp_gpu_canvas))
				(assert-true "the GPU blends it too, the same ramp" (mp-ramp? mp_gpu_pixels))
				(assert-true "within 3 of the CPU's at each pixel of the middle row"
					(every (# (<= (abs (- (mp-green mp_here_pixels %0) (mp-green mp_gpu_pixels %0))) 3))
						(map! (const !) '() 0 mp_size)))))
		(. mp_gpu :close)))
