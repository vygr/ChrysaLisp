(report-header "GPU: sub-frames, a frame as the mean of passes, and an app's own shader over the whole of it")

(import "gui/lisp.inc")
(import "lib/class/struct.inc")
(import "lib/gpu/sub_frames.inc")

;a render that only keeps what it is given
(defclass Sf-render (gpu) :nil
	(def this :gpu gpu :cull :back :given :nil)
	(defmethod :gpu? () (get :gpu this))
	(defmethod :size () '(64 32))
	(defmethod :files () '("v" "p"))
	(defmethod :frame (draws &optional passes) (def this :given (list draws passes)) :nil))

(defun sf-given (gpu n &optional over)
	; (sf-given gpu n [over]) -> (draws passes)
	;what the render is given of a frame of one draw, after one pass
	(defq render (Sf-render gpu))
	(sub-frames-frame render '((5 (vals) (pvals))) '(("sun" 8 8 :front ())) n 0 9 over)
	(get :given render))

(assert-list-eq "one sub-frame, the draws as they are" '(((5 (vals) (pvals))) (("sun" 8 8 :front ()))) (sf-given :t 1))
(assert-list-eq "nor any if the GPU does not draw it" '((5 (vals) (pvals))) (first (sf-given :nil 4)))
(bind '(sf_draws sf_passes) (sf-given :t 3))
(assert-list-eq "three, the mean alone is drawn, after the app's pass and theirs, the draws sent the once" '(1 ("sun" "f0" "f1" "f2") 2) (list
	(length sf_draws)
	(map (const first) sf_passes)
	(length (filter (# (eql (elem-get %0 4) :same)) sf_passes))))

;an app's own shader over it all, of one sub-frame or more
(defq sf_over '(("ov" "op") ((bend 1)) ("p front") ((7 () ()) (8 () ()))))
(bind '(sf_draws sf_passes) (sf-given :t 1 sf_over))
(assert-list-eq "with one of its own, a pass for one sub-frame, then what is over it, in order" '(("sun" "f0") (9 7 8)) (list
	(map (const first) sf_passes)
	(map (const first) sf_draws)))
(bind '(sf_mesh sf_vals sf_pvals sf_pics sf_files) (first sf_draws))
(assert-list-eq "by its files, its pictures after the four, told which are counted, and its own" '(("ov" "op") ("p f0" "p f1" "p f2" "p f3" "p front") (0 0 0 1)) (list
	sf_files
	sf_pics
	(map (# (n2i (n2d (second %0)))) (map (lambda (name) (some (# (if (eql (first %0) name) %0)) sf_pvals)) '(second third fourth bend)))))
(assert-list-eq "three of four" '(1 1 0)
	(map (lambda (name) (n2i (second (some (# (if (eql (first %0) name) %0)) (third (first (first (sf-given :t 3 sf_over)))))))) '(second third fourth)))
(assert-list-eq "none of it if the GPU does not draw it" '(5) (map (const first) (first (sf-given :nil 4 sf_over))))
