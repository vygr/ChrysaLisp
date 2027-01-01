(report-header "GPU: a render's frames are the CPU's while its GPU gets its shader ready, and of a 3D app only ever the GPU's")

(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")

;the GPU's first frame is waited for :gpu_warm, a second, then the frames
;are the CPU's till the GPU has drawn one: a driver can take seconds to
;build a shader the first time, 20 on the Pi. Here it is waited for not
;at all, and the render looked at at once, so it is set aside whatever
;the GPU, and the CPU's frames are drawn in this task, :farm :nil

(defq rp_canvas (canvas-shared 64 48 1)
	rp_vals (list (list 'resolution (list 64.0 48.0)) (list 'time 0.5)))
(cond
	((not rp_canvas) (test-skip "the CPU's frames while the GPU gets ready" "this host has no shared memory"))
	((= (gpu-format) +gpu_code_none) (test-skip "the CPU's frames while the GPU gets ready" "this host has no GPU"))
	(:t (defq render (Render-shade rp_canvas "apps/demos/surface/surface.shader")
			rp_select (list (mail-mbox)) rp_hows (list) rp_parked :nil rp_t0 (pii-time))
		(def render :gpu_warm 0 :farm :nil)
		(assert-eq "it starts on the GPU" :gpu (. render :mode))
		(assert-eq "the first frame is out with the GPU" :nil (. render :frame rp_vals))
		(. render :tick)
		;the farm parked, or :nil: nempty? of :nil is :t
		(assert-list-eq "looked at at once, the GPU is set aside, and the next frame may be given, it is drawn by the CPU, here, and said to be" (list :t :nil :t :here) (list
			(if (get :parked render) :t)
			(. render :busy)
			(. render :frame rp_vals)
			(get :how render)))
		;frames as an app gives them, till one is the GPU's: the one set
		;aside answers, and is the farm again, however long its shader took
		(until (or (find (get :how render) '(:gpu :gpu_copy)) (> (- (pii-time) rp_t0) (* 120 +second)))
			(mail-timeout (first rp_select) 20000 0)
			(bind '(idx msg) (. render :read rp_select 0))
			(if (get :parked render) (setq rp_parked :t))
			(unless (. render :busy) (. render :frame rp_vals))
			(. render :tick))
		(assert-list-eq "then the GPU draws them, it is ready, and is not set aside" '(:t :t :nil) (list
			(if (find (get :how render) '(:gpu :gpu_copy)) :t)
			(get :gpu_ready render)
			(get :parked render)))
		(assert-eq "nor set aside again" :nil (progn (. render :frame rp_vals) (. render :tick) (get :parked render)))
		(. render :close)))

;a 3D app's frames are only the GPU's, :gpu_only as (hold-ready) has it: one the GPU refuses, of a draw with depth
;and one without, is asked of it again, whether the app gives another or not, and the next that can be drawn is its
(defun rp-till (rp_render done)
	; (rp-till rp_render lambda) -> :t | :nil
	(defq select (list (mail-mbox)) began (pii-time))
	(until (or (done) (> (- (pii-time) began) (const (* 120 +second))))
		(mail-timeout (first select) 20000 0)
		(. rp_render :read select 0)
		(. rp_render :tick))
	(if (done) :t))

(unless (or (not rp_canvas) (= (gpu-format) +gpu_code_none))
	(defq rp_files '("lib/gpu/shaders/frame_vertex.shader" "tests/gpu/test_flat.shader") render (Render-tris rp_canvas (first rp_files) (second rp_files))
		rp_draw (list 0 '() '((tint (1.0 0.0 0.0))) '() rp_files))
	(def render :parks :nil :gpu_only :t)
	(. render :mesh 0 (floats -1f -1f 0f -1f 0f 1f -1f -1f 0f 1f -1f 1f))
	(. render :frame (list rp_draw (push (copy rp_draw) :flat)))
	(assert-list-eq "frames the GPU gives none of are still its, and asked of it again" '(:t :gpu :t) (list
		(rp-till render (# (> (get :lost render) 2)))
		(. render :mode)
		(starts-with "the GPU, which gave none of the last " (. render :how))))
	(rp-till render (# (not (. render :busy))))
	(. render :frame (list rp_draw))
	(assert-list-eq "the next it can draw is the GPU's, and none is lost" '(:t :gpu 0) (list
		(rp-till render (# (find (get :how render) '(:gpu :gpu_copy))))
		(. render :mode)
		(get :lost render)))
	(. render :close))
