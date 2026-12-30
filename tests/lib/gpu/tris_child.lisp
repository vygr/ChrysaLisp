(report-header "GPU: the child that draws strips of triangles on the CPU, what a frame of it does not ask")

(import "lib/gpu/tris.inc")
(import "gui/lisp.inc")
(import "./shaders/shade_kit.inc")

;tests/lib/gpu/tris.lisp has whole frames by a farm of them. Here one child,
;a mesh the left half of the frame, one the right half that goes round the
;other way, and one all of it
(enums +ct 0 (enum task reply ask))
(defq ct_size 8 ct_flat (list "lib/gpu/shaders/frame_vertex.shader" "tests/gpu/test_flat.shader")
	ct_mean (list (sk-file "sky_vertex") (sk-file "frames_mean")) ct_asked (list)
	ct_meshes (map (# (shader-verts-str (apply (const floats) (map (const n2f) %0))))
		'((-1.0 -1.0 0.0 -1.0 0.0 1.0  -1.0 -1.0 0.0 1.0 -1.0 1.0)
		(0.0 -1.0 1.0 1.0 1.0 -1.0  0.0 -1.0 0.0 1.0 1.0 1.0)
		(-1.0 -1.0 1.0 -1.0 1.0 1.0  -1.0 -1.0 1.0 1.0 -1.0 1.0)))
	ct_select (list (mail-mbox) (mail-mbox) (mail-mbox))
	ct_jobs (Jobs +shader_tris_child (elem-get ct_select +ct_task) (elem-get ct_select +ct_reply) 1 :here))

(defun ct-strip (files key y y1 fill draws)
	; (ct-strip files key y y1 fill draws) -> how
	;a strip drawn, a +drawn, its meshes sent as they are asked for
	(. ct_jobs :add (list (shader-strip (first files) (second files) (elem-get ct_select +ct_ask) key ct_size ct_size y y1 :t draws :nil fill)))
	(defq how :nil)
	(until how
		(defq msg (mail-read (elem-get ct_select (defq idx (mail-select ct_select)))))
		(case idx
			(+ct_task (. ct_jobs :launched msg))
			(+ct_reply (if (. ct_jobs :answered msg) (setq how (getf msg +strip_reply_drawn))))
			(:t (push ct_asked (getf msg +strip_ask_mesh))
				(shader-mesh-send msg (elem-get ct_meshes (getf msg +strip_ask_mesh))))))
	how)

(defun ct-draw (mesh tint &rest more)
	(cat (list mesh "" (shader-pack (shader-load (second ct_flat)) (list (list 'tint tint)))) more))

(assert-eq "pixels that are not there are not drawn on, and it says so" +drawn_none
	(ct-strip ct_flat 0 0 ct_size +argb_black (list (ct-draw 0 '(1.0 0.0 0.0)))))
(defq ct_canvas (canvas-shared ct_size ct_size 1))
(cond
	((not ct_canvas) (test-skip "strips on shared pixels" "this host has no shared memory"))
	(:t (defq ct_key (canvas-key ct_canvas) ct_at (lambda (&rest places) (map (lambda ((x y)) (sk-argb ct_canvas x y)) places)))
		(. ct_canvas :fill +argb_white)
		(assert-eq "it says it drew on them" +drawn_pixels (ct-strip ct_flat ct_key 4 ct_size +argb_blue
			(list (ct-draw 0 '(1.0 0.0 0.0)) (ct-draw 1 '(0.0 1.0 0.0)))))
		(assert-list-eq "its rows filled and drawn over, one that faces away left out" (list +argb_red +argb_red +argb_blue +argb_blue)
			(ct_at '(0 4) '(3 7) '(4 4) '(7 7)))
		(assert-list-eq "the rows over them as they were" (list +argb_white +argb_white) (ct_at '(0 3) '(7 3)))
		(ct-strip ct_flat ct_key 0 ct_size +argb_blue
			(list (ct-draw 0 '(1.0 0.0 0.0) 0 ct_size '() '() :front) (ct-draw 1 '(0.0 1.0 0.0) 0 ct_size '() '() :none)))
		(assert-list-eq "a draw's own cull is not the strip's" (list +argb_blue +argb_green) (ct_at '(1 4) '(6 4)))
		(ct-strip ct_flat ct_key 0 ct_size +argb_blue (list (ct-draw 0 '(1.0 0.0 0.0) 0 ct_size '() '() :flat) (ct-draw 1 '(0.0 1.0 0.0) 0 ct_size '() '() :flat)))
		(assert-list-eq "and flat leaves out none" (list +argb_red +argb_green) (ct_at '(1 4) '(6 4)))
		;the mean of a white picture and one that can not be found, half there,
		;over the blue
		(defq ct_white (canvas-shared 2 2 1))
		(. ct_white :fill +argb_white)
		(ct-strip ct_mean ct_key 0 ct_size +argb_blue (list (list 2 "" (shader-pack (shader-load (second ct_mean)) '((third 0.0) (fourth 0.0)))
			0 ct_size (list (shader-strip-texture ct_white) "0 2 2" "" ""))))
		(defq ct_argb (first (ct_at '(5 2))))
		(assert-true "a picture that is not there is one of nothing" (every (# (<= (abs (- (logand 0xff (>> ct_argb %0)) %1)) 2)) '(24 16 8 0) '(255 128 128 255)))
		(assert-list-eq "each mesh asked for the once" '(0 1 2) (sort (cat ct_asked) (const -)))))
(. ct_jobs :close)
