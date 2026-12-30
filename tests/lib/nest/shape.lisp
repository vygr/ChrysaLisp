;stands on the files of lib/nest .shader
;assures lib/nest/shape lib/nest/nest
(report-header "Shapes built of parts, and what a ray meets of many of them")
(import "lib/math/random.inc")
(import "lib/nest/nest.inc")
(import "lib/nest/shape.inc")
(import "././gpu/shaders/shade_kit.inc")

(defun ts-kernel (text)
	; (ts-kernel text) -> (program native)
	(defq program (shader-from-text text))
	(list program (shader-vp-kernel program)))

(defun ts-run ((program native) vals n bufs)
	; (ts-run (program native) vals num bufs)
	(shader-vp-run program native (shader-vp-frame program native vals) 0 n bufs))

(defun ts-far? (a b far)
	; (ts-far? a b far) -> :t | :nil
	(> (abs (- a b)) far))

;how far off some shapes a line of places is
(defq ts_ball (nest-part +nest_kind_ball 1 '(2 0 0)) ts_offs (ts-kernel (cat (shader-text "lib/nest/shape.shader") {
(defbuffer places :float :read)
(defbuffer answers :float :write)
(definput :int shape)
(defun main :void (:int i)
	(defq got (shape-at (vec3 (elem-get places (* i 3)) (elem-get places (+ (* i 3) 1)) (elem-get places (+ (* i 3) 2))) shape))
	(elem-set answers (* i 2) (:x got))
	(elem-set answers (+ (* i 2) 1) (:y got)))
})))

(defun ts-off (shape &rest places)
	; (ts-off shape (x y z) ...) -> ((off of) ...)
	(defq out (cap (* 2 (length places)) (floats)))
	(times (* 2 (length places)) (push out +float_0))
	(ts-run ts_offs (list (list 'shape 0)) (length places) (list shape (nums-convert (apply (const cat) (map (# (apply (const doubles) (map (const n2d) %0))) places)) (floats)) out))
	(map (# (list (n2q (first %0)) (n2i (second %0)))) (partition out 2)))

(defun ts-is (name want shape &rest places)
	; (ts-is name ((off of) ...) shape (x y z) ...)
	(assert-true name (every (lambda ((off of) (got_off got_of)) (and (< (abs (- off got_off)) 0.002) (= of got_of))) want
		(apply (const ts-off) (cat (list shape) places)))))

(ts-is "a ball, its middle, on it and off it" '((-2.0 1) (0.0 1) (3.0 1)) (nest-shape ts_ball) '(0 0 0) '(2 0 0) '(0 5 0))
(ts-is "a box, a corner of it and by a face" '((3.0 2) (1.0 2) (-1.0 2)) (nest-shape (nest-part +nest_kind_box 2 '(1 2 3))) '(3 4 4) '(0 0 4) '(0 0 0))
(ts-is "a rod stood on y, over it and beside it" '((1.0 1) (2.0 1)) (nest-shape (nest-part +nest_kind_rod 1 '(1 3 0))) '(0 4 0) '(3 1 0))
(ts-is "a cone, in it and beside its foot" '((-1.0 1) (1.0 1)) (nest-shape (nest-part +nest_kind_cone 1 '(2 1 2))) '(0 0 0) '(3 -1 0))
(ts-is "a ring, its middle and on it" '((3.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_ring 1 '(4 1 0))) '(0 0 0) '(0 0 5))
(ts-is "a gear, on the end of a tooth, over one and beside it, its middle, and between two" '((0.0 1) (2.0 1) (-1.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_gear 1 '(8 1 16)))
	'(8.9 0 0) '(8 3 0) '(0 0 0) (list (* 6.9 0.980785) 0 (* 6.9 0.19509)))
(ts-is "an ellipsoid, on it each way" '((0.0 1) (0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_ellipsoid 1 '(1 2 3))) '(1 0 0) '(0 2 0) '(0 0 3))
(ts-is "one moved, turned a quarter about z and rounded" '((0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_box 1 '(1 3 1) '(5 0 0) :nil :nil
	(quat-axis-angle (doubles +double_0 +double_0 +double_1) (* +double_pi +double_1/2)) 0.5)) '(8.5 0 0) '(5 1.5 0))
(ts-is "one cut out of another is of what the cut is of" '((1.0 2) (0.0 2) (-0.5 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 2 '(1 0 0) '(0 0 0) +nest_join_cut))
	'(0 0 0) '(1 0 0) '(2.5 0 0))
(ts-is "or of what was there, if of none" '((0.0 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 0 '(1 0 0) '(0 0 0) +nest_join_cut)) '(1 0 0))
(ts-is "where both are, of the one whose face is nearer" '((-1.0 2) (1.0 2)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 2 '(1 0 0) '(0 0 0) +nest_join_both)) '(0 0 0) '(2 0 0))
(ts-is "but a wall of it" '((2.0 1) (-0.5 1)) (nest-shape (nest-part +nest_kind_ball 1 '(3 0 0)) (nest-part +nest_kind_ball 0 '(0 0 0) '(0 0 0) +nest_join_shell 1.0)) '(0 0 0) '(2.5 0 0))
(ts-is "two run into each other, a quarter as deep as it is soft" '((-0.25 1)) (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(1 0 0)) (nest-part +nest_kind_ball 2 '(1 0 0) '(-1 0 0) +nest_join_melt 1.0)) '(0 0 0))

(bind '(ts_mid ts_half) (nest-shape-box (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(3 0 0)) (nest-part +nest_kind_box 1 '(1 2 1)) (nest-part +nest_kind_ball 1 '(9 0 0) '(0 0 0) +nest_join_cut))))
(assert-list-eq "the box round a shape is of what is put to it, not what is cut" '(1.5 0.0 0.0 2.5 2.0 1.0) (map (const n2q) (cat ts_mid ts_half)))
(defq ts_gear (nest-gear-boxes +double_8 +double_1 16 +double_4))
(assert-list-eq "a gear is a box to a tooth and one to two of them of its rim, as far out as they are" '(24 8.9 4.0)
	(list (length ts_gear) (n2q (+ (first (third (first ts_gear))) (first (first (first ts_gear))))) (n2q (- (first (third (elem-get ts_gear 16))) (first (first (elem-get ts_gear 16)))))))
(defun ts-rim (teeth)
	; (ts-rim teeth) -> num
	;the degrees of its rim, half way out, that are in no box of a gear, 1 inner
	(defq boxes (slice (nest-gear-boxes +double_8 +double_1 teeth +double_4) teeth -1) gaps 0)
	(times 360
		(defq a (* (n2d (!)) (const (/ +double_pi (n2d 180)))) at (doubles (* +double_5 (cos a)) +double_0 (* +double_5 (sin a))))
		(if (notany (lambda ((half turn mid)) (every (# (<= (abs %0) (+ %1 (const (n2d 0.001))))) (quat-vec3-rot (quat-conj turn) (nums-sub at mid)) half)) boxes) (++ gaps)))
	gaps)
(assert-list-eq "its rim has no gap, though there be a tooth over" '(0 0) (map (const ts-rim) '(16 15)))
(assert-error "no more parts than there may be" (apply (const nest-shape) (map (lambda (_) ts_ball) '(1 2 3 4 5 6 7 8 9))) "Too many parts")

;what a ray meets of many, balls and boxes turned any way, against a look at each
(defq ts_met (ts-kernel (cat (shader-text "lib/nest/nest.shader") {
(defbuffer rays :float :read)
(defbuffer answers :float :write)
(defun main :void (:int i)
	(defq from (vec3 (elem-get rays (* i 6)) (elem-get rays (+ (* i 6) 1)) (elem-get rays (+ (* i 6) 2)))
		way (vec3 (elem-get rays (+ (* i 6) 3)) (elem-get rays (+ (* i 6) 4)) (elem-get rays (+ (* i 6) 5)))
		got (nest-met from way 200.0 :nil) any (nest-met from way 200.0 :t) out (vec3 0.0))
	(if (>= (:y got) 0.0) (setq out (nest-out (+ from (* way (:x got))) (nest-thing (int (:y got))))))
	(elem-set answers (* i 6) (:x got))
	(elem-set answers (+ (* i 6) 1) (:y got))
	(elem-set answers (+ (* i 6) 2) (:y any))
	(elem-set answers (+ (* i 6) 3) (:x out))
	(elem-set answers (+ (* i 6) 4) (:y out))
	(elem-set answers (+ (* i 6) 5) (:z out)))
}))
	ts_shapes (list (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0))) (nest-shape (nest-part +nest_kind_box 1 '(1 2 0.5) '(1 0 0)))) ts_things (list) ts_rays (floats) ts_n 80 ts_lines 200)
(defq ts_seed 7)
(defun ts-some (n)
	; (ts-some num) -> double
	;up to so far either way, the same every run
	(/ (n2d (- (% (>> (setq ts_seed (rnd-hash-next ts_seed)) 8) (* n 200)) (* n 100))) (const (n2d 100))))
(times ts_n
	(push ts_things (list (doubles (ts-some 20) (ts-some 20) (ts-some 20)) (quat-unit (doubles (ts-some 1) (ts-some 1) (ts-some 1) (ts-some 1))) (logand (!) 1) (+ +double_1 (abs (ts-some 1))))))
(defq ts_boxes (nums-convert (apply (const cat) (map (lambda ((at turn shape big))
			(bind '(mid half) (nest-shape-box (elem-get ts_shapes shape)))
			(defq at (nums-add at (nums-scale (quat-vec3-rot turn mid) big)) half (nums-scale (nums-add (nest-turned-half turn half) (const (doubles +double_1/8 +double_1/8 +double_1/8))) big))
			(cat (nums-sub at half) (nums-add at half))) ts_things)) (floats))
	ts_sent (nest-sent (nest-fit (nest-rows (nest-order ts_boxes)) ts_boxes) (apply (const cat) (map (lambda ((at turn shape big))
		(nest-thing at turn (if (= shape 0) 0 (length (first ts_shapes))) big (!))) ts_things)))
	ts_lined (list))
(times ts_lines
	(defq from (doubles (ts-some 30) (ts-some 30) (ts-some 30)) way (vec-norm (nums-sub (doubles (ts-some 15) (ts-some 15) (ts-some 15)) from)))
	(push ts_lined (list from way)))
(defq ts_got (cap (* ts_lines 6) (floats)))
(times (* ts_lines 6) (push ts_got +float_0))
(ts-run ts_met '() ts_lines (list (apply (const cat) ts_shapes) ts_sent (nums-convert (apply (const cat) (map (const cat) (map (const first) ts_lined) (map (const second) ts_lined))) (floats)) ts_got))

(defun ts-true (from way)
	; (ts-true from way) -> (along id)
	;what it meets first, worked out, -1 -1 if nothing
	(defq best (const (n2d 200)) out -1)
	(each (lambda ((at turn shape big))
			(defq back (quat-conj turn) p (nums-scale (quat-vec3-rot back (nums-sub from at)) (/ +double_1 big)) w (nums-scale (quat-vec3-rot back way) (/ +double_1 big)) along :nil)
			(if (= shape 0)
				(progn
					(defq b (nums-dot p w) a (nums-dot w w) in (- (* b b) (* a (- (nums-dot p p) +double_1))))
					(if (>= in +double_0) (setq along (/ (- (neg b) (sqrt in)) a)))
					;0 if it starts in it, as of a box
					(if (<= (nums-dot p p) +double_1) (setq along +double_0)))
				(setq along (ray-box p w (doubles +double_0 +double_-2 +double_-1/2) (doubles +double_2 +double_2 +double_1/2) best)))
			(and along (<= +double_0 along best) (setq best along out (!))))
		ts_things)
	(list (if (< out 0) +double_-1 best) out))
(defq ts_wrong 0 ts_hits 0 ts_none 0)
(each (lambda ((from way) got)
		(bind '(along id) (ts-true from way))
		(bind '(got_along got_id any x y z) got)
		(if (>= id 0) (++ ts_hits))
		;met a hair off it, the more so the further it has come
		(if (or (/= id (n2i got_id)) (> (abs (- along (n2d got_along))) +double_1/10)) (++ ts_wrong))
		(if (nql (>= id 0) (>= (n2i any) 0)) (++ ts_none))
		(and (>= id 0) (> along +double_0) (> (nums-dot way (doubles (n2d x) (n2d y) (n2d z))) +double_1/10) (++ ts_none)))
	ts_lined (partition ts_got 6))
(assert-true "some of the lines meet something, and some nothing" (< 40 ts_hits 190))
(assert-true "each meets first what it should, where it should, 0 along if it starts in it" (= ts_wrong 0))
(assert-true "any will do for a shadow, and the way out is not from behind" (= ts_none 0))
(assert-list-eq "a part is as long by however few numbers its size is said" (list +nest_part_size +nest_part_size)
	(map (# (length (nest-part +nest_kind_ball 1 %0))) '((5) (5 0 0))))
