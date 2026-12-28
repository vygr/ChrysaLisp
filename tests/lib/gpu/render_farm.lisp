(report-header "GPU: the renders of an app, their frames by the CPU in its own task")

(import "lib/gpu/render_farm.inc")
(import "gui/lisp.inc")
(import "./shaders/shade_kit.inc")

;the modules render_pairs, render_instance, render_jitter, render_park and
;render_reversed have frames by the nodes and by the GPU, pairs, instances and
;passes. Here all is the CPU's
(defq mr_files '("lib/gpu/shaders/frame_vertex.shader" "tests/gpu/test_flat.shader") mr_canvas (Canvas 8 4 2)
	mr_render (Render-tris mr_canvas (first mr_files) (second mr_files))
	mr_left '(-1.0 -1.0 0.0 -1.0 0.0 1.0  -1.0 -1.0 0.0 1.0 -1.0 1.0)
	;the right half, the other way round
	mr_right '(0.0 -1.0 1.0 1.0 1.0 -1.0  0.0 -1.0 0.0 1.0 1.0 1.0)
	mr_draw (lambda (mesh tint &rest more) (cat (list mesh '() (list (list 'tint tint))) more)))
(defun mr-floats (nums)
	(apply (const floats) (map (const n2f) nums)))
(defun mr-frame (canvas &rest draws)
	; (mr-frame canvas draw ...) -> (left right)
	;a frame drawn, a pixel of each half of it
	(assert-eq "a frame drawn here is whole at once" :t (. mr_render :frame draws))
	(list (sk-argb canvas 1 1) (sk-argb canvas 6 1)))
(def mr_render :no_farm :t :clear +argb_blue)

(assert-eq "it is the CPU's when it is told" :cpu (. mr_render :mode :cpu))
(assert-eq "and says it is not the next frame's the GPU's" :nil (. mr_render :gpu?))
(assert-list-eq "a frame is the canvas's pixels, at its scale" '(16 8) (. mr_render :size))
(assert-list-eq "its two files" mr_files (. mr_render :files))
(assert-list-eq "a draw that names none has the shaders of them" '(:vertex :pixel) (map (const shader-stage) (. mr_render :pair :nil)))
(assert-eq "a pair named again is the one read" (. mr_render :pair (cat mr_files)) (. mr_render :pair (cat mr_files)))
(assert-list-eq "nothing to be got ready where the CPU draws" '() (. mr_render :ready (list mr_files)))

(setq mr_canvas (Canvas 8 4 1))
(assert-list-eq "another canvas is the one drawn on from the next frame, and its size the frame's" '(8 4)
	(. (. mr_render :canvas mr_canvas) :size))
(def mr_render :no_farm :t)
(. mr_render :mesh 0 (mr-floats mr_left))
(. mr_render :mesh 1 (mr-floats mr_right))
(assert-list-eq "a mesh is drawn over what a frame is filled with, one that faces away is not" (list +argb_red +argb_blue)
	(mr-frame mr_canvas (mr_draw 0 '(1.0 0.0 0.0)) (mr_draw 1 '(0.0 1.0 0.0))))
(assert-list-eq "a draw's own cull is not the render's" (list +argb_blue +argb_green)
	(mr-frame mr_canvas (mr_draw 0 '(1.0 0.0 0.0) '() :nil :front) (mr_draw 1 '(0.0 1.0 0.0) '() :nil :none)))
(assert-list-eq "a draw that names what a pass drew is the GPU's alone" (list +argb_blue +argb_green)
	(mr-frame mr_canvas (mr_draw 0 '(1.0 0.0 0.0) '("p sun")) (mr_draw 1 '(0.0 1.0 0.0) '() :nil :none)))
(assert-list-eq "a mesh no longer there is not drawn" (list +argb_blue +argb_blue) (progn (. mr_render :unmesh 0) (mr-frame mr_canvas (mr_draw 0 '(1.0 0.0 0.0)))))

;a mesh the app has not told of is asked for, the once, its bytes will do
(defq mr_asked (list))
(def mr_render :mesh_fn (lambda (id) (push mr_asked id) (if (= id 5) (shader-verts-str (mr-floats mr_left)))))
(assert-list-eq "a mesh asked of the app" (list +argb_red +argb_blue) (mr-frame mr_canvas (mr_draw 5 '(1.0 0.0 0.0))))
(mr-frame mr_canvas (mr_draw 5 '(1.0 0.0 0.0)))
(assert-list-eq "is asked for the once" '(5) mr_asked)
(. mr_render :forget)
(mr-frame mr_canvas (mr_draw 5 '(1.0 0.0 0.0)))
(assert-list-eq "and again once all are forgotten" '(5 5) mr_asked)
(assert-true "how it was drawn is said" (and (starts-with "native code, on this node, " (. mr_render :how)) (ends-with "ms a frame" (. mr_render :how))))
(assert-eq "nothing is out, drawn or let go of" :nil (or (. mr_render :busy) (. (. mr_render :drop) :busy) (. (. mr_render :stop) :busy)))
(. mr_render :close)

;a pixel shader over all of a canvas
(defq mr_shade (Render-shade mr_canvas (second mr_files)))
(def mr_shade :farm :nil)
(. mr_shade :mode :cpu)
(assert-true "a frame of a pixel shader is every pixel of it" (and (. mr_shade :frame '((tint (0.0 1.0 0.0))))
	(every (lambda ((x y)) (= (sk-argb mr_canvas x y) +argb_green)) '((0 0) (7 0) (0 3) (7 3) (4 2)))))
(. mr_shade :close)

;the app's own mail is read by the render, with its own mailboxes among it
(defq mr_select (list (mail-mbox) (mail-mbox)))
(mail-send (second mr_select) "hello")
(assert-list-eq "mail of the app's comes to it by the app's own number" '(1 "hello") (. mr_render :read mr_select 1))

;work of an app's own, a number doubled by each child, (jobs_child)
(structure +mr_work +job_size
	(long num die wait))
(structure +mr_reply +job_reply_size
	(long num))
(defq mr_got (list) mr_work (Render-work :nil "tests/system/data/jobs_child.lisp"))
(def mr_work :herd '(2 2 1) :reply_fn (lambda (msg) (push mr_got (getf msg +mr_reply_num)) :t))
(assert-eq "with no child for a GPU it is the CPU's" :cpu (. mr_work :mode))
(assert-eq "and can not be the GPU's" :cpu (. mr_work :mode :gpu))
(assert-eq "its jobs are out" :nil (. mr_work :frame (map (# (setf-> (str-alloc +mr_work_size) (+mr_work_num %0) (+mr_work_die 0) (+mr_work_wait 0))) '(1 2 3 4 5))))
(assert-true "it is busy with them" (. mr_work :busy))
(while (. mr_work :busy) (. mr_work :read mr_select 1))
(assert-list-eq "till every one is answered" '(2 4 6 8 10) (sort mr_got (const -)))
(. mr_work :close)
;a frame in the app's task is its own function's to draw
(defq mr_here (Render-work mr_canvas "tests/system/data/jobs_child.lisp"))
(def mr_here :here_fn (lambda (canvas) (. canvas :fill +argb_magenta)))
(assert-true "a frame of it here is the app's to draw" (and (. mr_here :here) (= (sk-argb mr_canvas 3 3) +argb_magenta) (not (. mr_here :busy))))
(def mr_here :here_fn (lambda (canvas) (. canvas :fill +argb_cyan)) :mode :cpu)
(. mr_here :frame)
(assert-list-eq "so is one asked for as any is, with no farm made" (list :t :nil)
	(list (= (sk-argb mr_canvas 3 3) +argb_cyan) (get :jobs mr_here)))
(. mr_here :close)
