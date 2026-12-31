(report-header "Math: the Pcb router's native line test, against its Lisp, apps/science/pcb/layer.inc")

;hit-line is native, with the test of (hit-line?) done in it, the same
;fixed point. Each record in a bucket of its own, so a record and a line
;are asked of both
(defq *app_root* "apps/science/pcb/")
(import "apps/science/pcb/layer.inc")

(defq ph_id 0)
(defun ph-native (record line)
	(hit-line (list (list record)) 0 0 0 0 1 (setq ph_id (inc ph_id)) line))
(defun ph-lisp (record line)
	(if (hit-line? record line) :t :nil))

;random lines, points as pads are, along each axis and any way, and
;lines near each, at sixteenths and between
(defun ph-c () (n2q (/ (random 3200) 16)))
(defun ph-f () (/ (n2q (random 1000)) 1000.0))
(defun ph-line ()
	(defq x (+ (ph-c) (ph-f)) y (+ (ph-c) (ph-f)) r (ph-f) g (* 0.2 (ph-f)))
	(case (random 4)
		(0 (Layer-line x y x y r g))
		(1 (Layer-line x y (+ x (ph-c)) y r g))
		(2 (Layer-line x y x (+ y (ph-c)) r g))
		(:t (Layer-line x y (+ x (- (ph-c) 100.0) (ph-f)) (+ y (- (ph-c) 100.0) (ph-f)) r g))))
(defun ph-near (line)
	(Layer-line (+ (first line) (- (ph-f) 0.5)) (+ (second line) (- (ph-f) 0.5))
		(+ (third line) (- (* 3.0 (ph-f)) 1.5)) (+ (elem-get line 3) (- (* 3.0 (ph-f)) 1.5))
		(ph-f) (* 0.2 (ph-f))))
(defq ph_same 0 ph_hits 0 ph_n 1000)
(times ph_n
	(defq line (ph-line) record (Record 0 line)
		query (if (= (random 2) 0) (ph-line) (ph-near line))
		want (ph-lisp record query))
	(if want (++ ph_hits))
	(if (eql want (ph-native record query)) (++ ph_same)))
(assert-list-eq "random lines, the same as the Lisp each time, and some of them hit, some not" (list ph_n :t) (list
	ph_same
	(< 0 ph_hits ph_n)))
