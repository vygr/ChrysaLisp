(report-header "GPU: instances, a mesh drawn as many, each where and how its instance says")

(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")

(defq ti_size 64 ti_files '("tests/gpu/test_instance_vertex.shader" "tests/gpu/test_instance_pixel.shader"))

(defq ti_vert (shader-load (first ti_files)))
(assert-list-eq "a vertex shader's attrs, the vertex's then the instance's"
	'((corner :vec2) (at :vec2) (tint :vec3)) (shader-attrs ti_vert))
(assert-list-eq "its instance attrs" '((at :vec2) (tint :vec3)) (shader-instances ti_vert))
(assert-list-eq "its vertex attrs" '((corner :vec2)) (shader-vertex-attrs ti_vert))
(assert-eq "an instance is five floats" 5 (shader-instance-floats ti_vert))
(assert-eq "an instance's after every vertex, for the nodes" 14
	(length (shader-instance-expand ti_vert (apply (const floats) (map (const n2f) '(1 2 3 4)))
		(apply (const floats) (map (const n2f) '(5 6 7 8 9))))))
(assert-error "an instance attr in a pixel shader"
	(shader-compile (shader-read (string-stream "(definstance :vec2 at) (defun main :vec4 (:vec2 frag) (vec4 1.0))")))
	{Shader, a pixel shader has no attrs !})

(defun ti-pixels (canvas)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* ti_size ti_size 4)))

(defun ti-rgb (pixels x y)
	(logand (get-uint pixels (* 4 (+ (* y ti_size) x))) 0xffffff))

(defun ti-render (canvas cpu)
	(defq render (Render-tris canvas (first ti_files) (second ti_files)))
	(def render :clear +argb_black)
	;a square, corners -1 to 1, and three of it: red top left, green top
	;right, blue below
	(. render :mesh 0 (apply (const floats) (map (const n2f) '(-1.0 -1.0 1.0 -1.0 1.0 1.0 -1.0 -1.0 1.0 1.0 -1.0 1.0))))
	(. render :mesh 1 (apply (const floats) (map (const n2f) '(-0.5 0.5 1.0 0.0 0.0 0.5 0.5 0.0 1.0 0.0 0.0 -0.5 0.0 0.0 1.0))))
	;and each a mesh of one instance of its own, for a run
	(each (# (. render :mesh (+ 2 (!)) (apply (const floats) (map (const n2f) %0))))
		'((-0.5 0.5 1.0 0.0 0.0) (0.5 0.5 0.0 1.0 0.0) (0.0 -0.5 0.0 0.0 1.0)))
	(when cpu (def render :no_farm :t) (. render :mode :cpu))
	render)

;the three by the mesh of them, kept as a mesh is, or carried by the draw
;itself, each frame, as a thing that moves has them
(defq ti_kept (list (list (list 0 1) '() '()))
	ti_carried (list (list (list 0 (apply (const floats) (map (const n2f)
		'(-0.5 0.5 1.0 0.0 0.0 0.5 0.5 0.0 1.0 0.0 0.0 -0.5 0.0 0.0 1.0)))) '() '()))
	;two draws with the very same instances and one between with its own,
	;each alike but for them: sent the once, and the rest of a draw not again
	ti_two (apply (const floats) (map (const n2f) '(-0.5 0.5 1.0 0.0 0.0 0.5 0.5 0.0 1.0 0.0)))
	;one draw with a run after it, two more of the mesh by the instances of others
	ti_run (list (list (list 0 2 (nums 0 3 0 4)) '() '()))
	ti_shared (map (# (list (list 0 %0) '() '())) (list ti_two (apply (const floats) (map (const n2f) '(0.0 -0.5 0.0 0.0 1.0))) ti_two))
	ti_draws ti_kept)

(defun ti-check (pixels how)
	(assert-true (cat how ": each instance where it says, its colour")
		(and (= (ti-rgb pixels 16 16) 0xff0000) (= (ti-rgb pixels 48 16) 0x00ff00) (= (ti-rgb pixels 32 48) 0x0000ff)))
	(assert-true (cat how ": nothing between them") (= (ti-rgb pixels 32 16) 0)))

(defun ti-until (render hows)
	;frames given till one is drawn as one of hows, or two minutes
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (find (get :how render) hows) (> (- (pii-time) t0) (const (* 120 +second))))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. render :read select 0))
		(when idx
			(unless (. render :busy) (. render :frame ti_draws))
			(. render :tick)))
	(find (get :how render) hows))

(defun ti-all (draws kind)
	(setq ti_draws draws)
	(defq ti_canvas (canvas-shared ti_size ti_size 1) ti_here (ti-render ti_canvas :t))
		(assert-eq "a frame in this task is drawn at once" :t (. ti_here :frame ti_draws))
		(ti-check (ti-pixels ti_canvas) (cat "the CPU" kind))
		(. ti_here :close)
		;by the nodes, a strip each, each child making the one mesh of them
		(defq ti_farm_canvas (canvas-shared ti_size ti_size 1) ti_farm (ti-render ti_farm_canvas :nil))
		(. ti_farm :mode :cpu)
		(cond
			((< (length (lisp-nodes :t)) 2) (test-skip "the nodes' instances" "this machine has one node"))
			((not (ti-until ti_farm '(:farm))) (assert-eq "the nodes draw a frame" :farm (get :how ti_farm)))
			(:t (ti-check (ti-pixels ti_farm_canvas) (cat "the nodes" kind))))
		(. ti_farm :close)
		(defq ti_gpu_canvas (canvas-shared ti_size ti_size 1) ti_gpu (ti-render ti_gpu_canvas :nil))
		(cond
			((= (gpu-format) +gpu_code_none) (test-skip "the GPU's instances" "this host has no GPU"))
			((not (ti-until ti_gpu '(:gpu :gpu_copy))) (assert-eq "the GPU draws a frame" :gpu (get :how ti_gpu)))
			((eql (get :how ti_gpu) :gpu) (test-skip "the GPU's instances" "drawn straight into the texture"))
			(:t (ti-check (ti-pixels ti_gpu_canvas) (cat "the GPU" kind))))
		(. ti_gpu :close))

(cond
	((not (canvas-shared ti_size ti_size 1)) (test-skip "instances" "this host has no shared memory"))
	(:t (ti-all ti_kept "")
		(ti-all ti_carried ", carried by the draw")
		(ti-all ti_run ", a draw and its run")
		(ti-all ti_shared ", carried by two draws")))

;a draw an app packs itself, as a strip takes it, (id vblock pblock y y1
;pictures), drawn by its own :here_fn in this task: its row is where a
;draw's pictures would be, and is not taken for them
(when (defq ti_strip_canvas (canvas-shared 8 8 1))
	(defq ti_strip (Render-tris ti_strip_canvas (first ti_files) (second ti_files)))
	;its :here_fn keeps what it is given, so the draw it was handed is held
	;to, not what the test's own function says
	(defq ti_here :nil)
	(def ti_strip :here_fn (lambda (canvas draws) (setq ti_here draws) :t) :no_farm :t)
	(. ti_strip :mode :cpu)
	(. ti_strip :frame (list (list 0 "" "" 470 480 '())))
	(assert-list-eq "a draw packed as a strip is drawn in this task, by its :here_fn"
		(list (list 0 "" "" 470 480 '())) ti_here)
	(. ti_strip :close))
