;stands on the files of lib/nest .shader
;assures lib/nest/shape lib/nest/nest lib/nest/names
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
	; (ts-is name ((off of) ...) shape (x y z) ...) -> () | ((name got))
	;is it so far off each place, and of what
	(defq got (apply (const ts-off) (cat (list shape) places)))
	(if (every (lambda ((off of) (got_off got_of)) (and (< (abs (- off got_off)) 0.002) (= of got_of))) want got)
		'() (list (list name got))))

(assert-list-eq "how far off each kind of part is: those told otherwise, and what" '() (cat
	(ts-is "a ball, its middle, on it and off it" '((-2.0 1) (0.0 1) (3.0 1)) (nest-shape ts_ball) '(0 0 0) '(2 0 0) '(0 5 0))
	(ts-is "a box, a corner of it and by a face" '((3.0 2) (1.0 2) (-1.0 2)) (nest-shape (nest-part +nest_kind_box 2 '(1 2 3))) '(3 4 4) '(0 0 4) '(0 0 0))
	(ts-is "a rod stood on y, over it and beside it" '((1.0 1) (2.0 1)) (nest-shape (nest-part +nest_kind_rod 1 '(1 3 0))) '(0 4 0) '(3 1 0))
	(ts-is "a cone, in it and beside its foot" '((-1.0 1) (1.0 1)) (nest-shape (nest-part +nest_kind_cone 1 '(2 1 2))) '(0 0 0) '(3 -1 0))
	(ts-is "a ring, its middle and on it" '((3.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_ring 1 '(4 1 0))) '(0 0 0) '(0 0 5))
	(ts-is "a gear, on the end of a tooth, over one and beside it, its middle, and between two" '((0.0 1) (2.0 1) (-1.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_gear 1 '(8 1 16)))
		'(8.9 0 0) '(8 3 0) '(0 0 0) (list (* 6.9 0.980785) 0 (* 6.9 0.19509)))
	(ts-is "an ellipsoid, on it each way" '((0.0 1) (0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_ellipsoid 1 '(1 2 3))) '(1 0 0) '(0 2 0) '(0 0 3))
	(ts-is "one moved, turned a quarter about z and rounded" '((0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_box 1 '(1 3 1) '(5 0 0) :nil :nil
		(quat-axis-angle (doubles +double_0 +double_0 +double_1) (* +double_pi +double_1/2)) 0.5)) '(8.5 0 0) '(5 1.5 0))))
(assert-list-eq "parts joined, cut and run into each other: those told otherwise, and what" '() (cat
	(ts-is "one cut out of another is of what the cut is of" '((1.0 2) (0.0 2) (-0.5 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 2 '(1 0 0) '(0 0 0) +nest_join_cut))
		'(0 0 0) '(1 0 0) '(2.5 0 0))
	(ts-is "or of what was there, if of none" '((0.0 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 0 '(1 0 0) '(0 0 0) +nest_join_cut)) '(1 0 0))
	(ts-is "where both are, of the one whose face is nearer" '((-1.0 2) (1.0 2)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 2 '(1 0 0) '(0 0 0) +nest_join_both)) '(0 0 0) '(2 0 0))
	(ts-is "but a wall of it" '((2.0 1) (-0.5 1)) (nest-shape (nest-part +nest_kind_ball 1 '(3 0 0)) (nest-part +nest_kind_ball 0 '(0 0 0) '(0 0 0) +nest_join_shell 1.0)) '(0 0 0) '(2.5 0 0))
	(ts-is "a soft cut takes a quarter as much more off its edge as it is soft" '((-0.75 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 0 '(1 0 0) '(0 0 0) +nest_join_cut 1.0)) '(2 0 0))
	(ts-is "and so does the soft edge of what is in both" '((-0.75 1)) (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 2 '(3 0 0) '(0 0 0) +nest_join_both 1.0)) '(2 0 0))
	(ts-is "a solid's cut is as soft" '((-0.75 1)) (nest-solid (list (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)))) (list (nest-shape (nest-part +nest_kind_ball 0 '(1 0 0)))) 0 1.0) '(2 0 0))
	(ts-is "two run into each other, a quarter as deep as it is soft" '((-0.25 1)) (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(1 0 0)) (nest-part +nest_kind_ball 2 '(1 0 0) '(-1 0 0) +nest_join_melt 1.0)) '(0 0 0))))

;one made three times as big is three times as far off from three times as far out, each of its parts of
;what it is told, and the teeth of a gear are as many
(defun ts-scaled (name shape &rest places)
	; (ts-scaled name shape (x y z) ...) -> () | ((name want got))
	(defq want (map (lambda ((off of)) (list (* off 3.0) (+ of 10))) (apply (const ts-off) (cat (list shape) places)))
		got (apply (const ts-off) (cat (list (nest-scaled shape 3 (# (+ %0 10)))) (map (# (map (# (* (n2q %0) 3.0)) %0)) places))))
	(if (every (lambda ((off of) (got_off got_of)) (and (< (abs (- off got_off)) 0.01) (= of got_of))) want got) '() (list (list name want got))))
(assert-list-eq "a shape made bigger: those that are another shape then" '() (cat
	(ts-scaled "parts, one that melts, and one cut" (nest-shape (nest-part +nest_kind_cone 1 '(1 2 0.5) '(1 0 0)) (nest-part +nest_kind_ball 2 '(1) '(0 1 0) +nest_join_melt 0.5)
		(nest-part +nest_kind_box 3 '(0.5 0.5 0.5) '(0 2 0) +nest_join_cut)) '(0 0 0) '(3 1 2) '(0 2 0.2))
	(ts-scaled "a gear" (nest-shape (nest-part +nest_kind_gear 1 '(8 1 16))) '(8.9 0 0) '(8 3 0) '(9 0 2))
	(ts-scaled "a solid" (nest-solid (list (nest-shape (nest-part +nest_kind_box 1 '(3 3 3))) (nest-shape (nest-part +nest_kind_ball 2 '(1) '(4 0 0)))) (list (nest-shape (nest-part +nest_kind_ball 3 '(1)))) 0.5 0.25)
		'(0 0 0) '(3.5 1 0) '(0 4 0))))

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
(defq ts_balls (list))
(times (inc +nest_parts_most) (push ts_balls ts_ball))
(assert-error "no more parts than there may be" (apply (const nest-shape) ts_balls) "Too many parts")

;what a ray meets of many, balls and boxes turned any way, against a look at each
(defq ts_met (ts-kernel (cat (shader-text "lib/nest/nest.shader") {
(defbuffer rays :float :read)
(defbuffer answers :float :write)
(defun main :void (:int i)
	(defq from (vec3 (elem-get rays (* i 6)) (elem-get rays (+ (* i 6) 1)) (elem-get rays (+ (* i 6) 2)))
		way (vec3 (elem-get rays (+ (* i 6) 3)) (elem-get rays (+ (* i 6) 4)) (elem-get rays (+ (* i 6) 5)))
		got (nest-met from way 200.0 :nil) any (nest-met from way 200.0 :t) out (vec3 0.0) which -1.0)
	(when (>= (:y got) 0.0)
		(setq which (elem-get nest_rows (+ (int (:y got)) +nest_thing_own)))
		(setq out (nest-out (+ from (* way (:x got))) (int (:y got)))))
	(elem-set answers (* i 6) (:x got))
	(elem-set answers (+ (* i 6) 1) which)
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
	ts_split (/ ts_n 4) ts_all (map (lambda ((at turn shape big)) (nest-thing at turn (if (= shape 0) 0 (length (first ts_shapes))) big (!))) ts_things)
	ts_part (lambda (from to)
		;some of them as one run
		(defq boxes (slice ts_boxes (* from +nest_box_size) (* to +nest_box_size)) rows (nest-fit (apply (const nest-rows) (nest-cut boxes)) boxes))
		(list rows (nest-links rows) (apply (const cat) (slice ts_all from to))))
	;most of them still, no lamps, and the rest what moves
	ts_sent (nest-sent (list (ts_part 0 (- ts_n ts_split)) (list (floats) (floats) (doubles)) (ts_part (- ts_n ts_split) ts_n)))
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
(assert-list-eq "some of the lines meet something, and some nothing, each meets first what it should, where it should, 0 along if it starts in it, any will do for a shadow, and the way out is not from behind" '(:t :t :t) (list
	(< 40 ts_hits 190)
	(= ts_wrong 0)
	(= ts_none 0)))
(assert-list-eq "a block is as big as was said, its round edges and all" (doubles +double_4 +double_3 +double_2) (nest-part-half (nest-block 1 '(4 3 2) 0.5)))
(assert-list-eq "a part is as long by however few numbers its size is said" (list +nest_part_size +nest_part_size)
	(map (# (length (nest-part +nest_kind_ball 1 %0))) '((5) (5 0 0))))

;what goes round one another round a ring, twists, winds and is let through, where each can be said
(assert-list-eq "how far off more of them are: those told otherwise, and what" '() (cat
	(ts-is "two strands with no turn, in each, between them and far off" '((-0.5 1) (-0.5 1) (0.5 1) (14.5 1)) (nest-shape (nest-part +nest_kind_strands 1 '(4 1 0.5 0))) '(5 0 0) '(0 0 3) '(4 0 0) '(20 0 0))
	(ts-is "with half a turn one is over the other half way round" '((-0.4961 1) (-0.4961 1)) (nest-shape (nest-part +nest_kind_strands 1 '(4 1 0.5 0.5))) '(-4 1 0) '(-4 -1 0))
	(ts-is "a band, its edge, its face, and that it stands on its edge half way round" '((0.0 1) (0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_band 1 '(4 1 0.25 0.5))) '(5 0 0) '(4 0.25 0) '(-4 1 0))
	(ts-is "a post with half a turn in it, its side, its corner an eighth round, and over it" '((0.0 1) (0.0 1) (2.0 1)) (nest-shape (nest-part +nest_kind_twist 1 '(1 3 0.5))) '(1 0 0) (list 1.41421 1.5 0) '(0 5 0))))
;what winds is no fatter for being round than was said, or a ray would step into it
(assert-list-eq "how far off more of them are: those told otherwise, and what" '() (cat
	(ts-is "a twisted post with round edges, its side" '((0.0 1)) (nest-shape (nest-part +nest_kind_twist 1 '(1 3 0.5) '(0 0 0) +nest_join_add 0 :nil 0.5)) '(1.5 0 0))
	(ts-is "a band with round edges, its edge and its face" '((0.0 1) (0.0 1)) (nest-shape (nest-part +nest_kind_band 1 '(4 1 0.25 0.5) '(0 0 0) +nest_join_add 0 :nil 0.5)) '(5.5 0 0) '(4 0.75 0))
	(ts-is "one side of a sheet, on it, out of it and in it" '((0.0 2) (0.7351 2) (-0.7351 2)) (nest-shape (nest-part +nest_kind_ball 1 '(10)) (nest-part +nest_kind_sheet 2 '(8 0) '(0 0 0) +nest_join_both)) '(0 0 0) '(2 0 0) '(-2 0 0))
	(ts-is "a sponge, its middle and a corner of it" '((1.0 1) (-1.0 1)) (nest-shape (nest-part +nest_kind_sponge 1 '(3 1))) '(0 0 0) '(2 2 2))
	(ts-is "and let through again there" '((0.3333 1)) (nest-shape (nest-part +nest_kind_sponge 1 '(3 2))) '(2 2 2))))
(assert-true "the box each is in" (every (# (< (vec-length (nums-sub (nest-part-half %0) (apply (const doubles) (map (const n2d) %1)))) (const (n2d 0.001))))
	(list (nest-part +nest_kind_strands 1 '(4 1 0.5 0.5)) (nest-part +nest_kind_band 1 '(4 0.3 0.4 0.5)) (nest-part +nest_kind_twist 1 '(1 3 0.5)) (nest-part +nest_kind_sponge 1 '(3 1)))
	'((5.5 1.5 5.5) (4.5 0.5 4.5) (1.4142 3 1.4142) (3 3 3))))

;how far on a ray is out of what is seen through, from where it meets it
(defq ts_past (ts-kernel (cat (shader-text "lib/nest/nest.shader") {
(defbuffer answers :float :write)
(defun main :void (:int i)
	(defq way (vec3 1.0 0.0 0.0) got (nest-met (vec3 -10.0 0.0 0.0) way 100.0 :nil))
	(elem-set answers i (nest-past (+ (vec3 -10.0 0.0 0.0) (* way (:x got))) way (int (:y got)))))
})))
(defun ts-through (shape &optional by)
	; (ts-through shape [by]) -> double
	(defq rows (nest-of (doubles +double_-4 +double_-4 +double_-4 +double_4 +double_4 +double_4)) out (floats +float_0)
		still (list rows (nest-links rows) (nest-thing (doubles +double_0 +double_0 +double_0) (quat-unity) 0 +double_1 0)) none (list (floats) (floats) (doubles)))
	(ts-run (ifn by ts_past) '() 1 (list shape (nest-sent (list still none)) out))
	(n2d (first out)))
(assert-true "a ball of glass is gone right through, and a bubble only through the wall of it" (every (# (< (abs (- (ts-through %0) (n2d %1))) (const (n2d 0.12))))
	(list (nest-shape (nest-part +nest_kind_ball 1 '(4))) (nest-shape (nest-part +nest_kind_ball 1 '(4)) (nest-part +nest_kind_ball 0 '(0) '(0 0 0) +nest_join_shell 1))) '(8 1)))

;where a ray that is in it comes out of a shape, of each way there is to be told it
(defq ts_leaves (ts-kernel (cat (shader-text "lib/nest/nest.shader") {
(defbuffer answers :float :write)
(defun main :void (:int i)
	(elem-set answers i (nest-leaves (vec3 -1.0 0.0 0.0) (vec3 1.0 0.0 0.0) (int (:w (nest-four (* +nest_in_still +nest_run_size)))))))
})))
(assert-list-eq "what is seen through is come out of at its own side, not that of the box it is in" '(:t :t :t :t :t) (map (# (if (< (abs (- (ts-through %0 ts_leaves) (n2d %1))) (const (n2d 0.02))) :t))
	(list (nest-shape (nest-part +nest_kind_ball 1 '(4))) (nest-shape (nest-part +nest_kind_box 1 '(3 1 1) '(0 -1.5 0) :nil :nil :nil 1)) (nest-shape (nest-part +nest_kind_cone 1 '(3 2 1)))
		(nest-shape (nest-part +nest_kind_ball 1 '(5) '(-3 0 0)) (nest-part +nest_kind_ball 1 '(5) '(3 0 0) +nest_join_both)) (nest-shape (nest-part +nest_kind_ring 1 '(1 1))))
	'(5.0 4.866 3.0 3.0 1.0)))

(assert-list-eq "a wedge, its slope, its top edge and over its foot" '() (ts-is "a wedge, its slope, its top edge and over its foot" '((0.0 1) (0.0 1) (1.0 1)) (nest-shape (nest-part +nest_kind_wedge 1 '(3 1 1))) '(0 0 0) '(0 1 -1) (list 0 0.7071 0.7071)))

;a solid of any number is as a shape of the same parts is, that looks at them all
(defq ts_wall (nest-part +nest_kind_box 1 '(12 6 1)) ts_post (nest-part +nest_kind_box 2 '(1 7 2) '(13 0 0)) ts_holes (list
		(nest-part +nest_kind_box 3 '(1 2 2) '(-8 0 0) +nest_join_cut) (nest-part +nest_kind_box 0 '(1 2 2) '(-3 0 0) +nest_join_cut)
		(nest-part +nest_kind_ball 4 '(1.5) '(3 0 0) +nest_join_cut) (nest-part +nest_kind_box 3 '(1 2 2) '(8 0 0) +nest_join_cut))
	ts_listed (apply (const nest-shape) (cat (list ts_wall ts_post) ts_holes))
	ts_cut (lambda (part) (defq part (cat part)) (elem-set part +nest_part_join +double_0) (nest-shape part))
	ts_solid (nest-solid (list (nest-shape ts_wall) (nest-shape ts_post)) (map ts_cut ts_holes))
	ts_places (list))
(times 400 (push ts_places (map (const n2q) (list (ts-some 16) (ts-some 8) (ts-some 3)))))
(defq ts_offs_a (apply (const ts-off) (cat (list ts_listed) ts_places)) ts_offs_b (apply (const ts-off) (cat (list ts_solid) ts_places)))
(assert-true "a solid is as far off as all of it looked at, out of it, on it and in it, and of the same"
	(every (lambda ((a of_a) (b of_b)) (and (< (abs (- a b)) 0.002) (= of_a of_b))) ts_offs_a ts_offs_b))
(assert-list-eq "places of each material were tried, in it and out, and the box round it is of what is put together" (list :t (map (const str) (nest-shape-box ts_listed))) (list
	(and (every (lambda (of) (some (# (and (>= (first %0) 0.0) (= (second %0) of))) ts_offs_a)) '(1 2 3 4)) (some (# (< (first %0) 0.0)) ts_offs_a) :t)
	(map (const str) (nest-shape-box ts_solid))))
(assert-list-eq "two shapes of a solid run into each other" '() (ts-is "two shapes of a solid run into each other" '((-0.25 1)) (nest-solid (list (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(1 0 0))) (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(-1 0 0)))) :nil 1.0) '(0 0 0)))
(assert-error "no solid in a solid" (nest-solid (list ts_solid)) "A solid in a solid")
(assert-list-eq "and one that runs into the next does so as far off as that is felt" '() (ts-is "and one that runs into the next does so as far off as that is felt" '((1.25 1) (0.0 1)) (nest-solid (map (# (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) %0))) '((0 0 0) (0 5.5 0))) :nil 2.0) '(0 2.75 0) '(0 -1 0)))
(assert-list-eq "the box round what is melted has room for how both swell" '(2.25 1.25 1.25)
	(map (const n2q) (second (nest-shape-box (nest-shape (nest-part +nest_kind_ball 1 '(1 0 0) '(-1 0 0)) (nest-part +nest_kind_ball 1 '(1 0 0) '(1 0 0) +nest_join_melt 1.0))))))

;a world that goes round by 100, a block astride its side, there by both, and rays that go all
;but along the side, over it by less than a float has: each comes in by the other and meets it
(defq ts_side (nest-shape (nest-part +nest_kind_box 1 '(8 8 2)))
	ts_astride (nums-convert (apply (const cat) (map (lambda (x) (doubles (n2d (- x 9)) (const (neg +double_9)) +double_-3 (n2d (+ x 9)) +double_9 +double_3)) '(50 -50))) (floats))
	ts_rows (nest-fit (apply (const nest-rows) (nest-cut ts_astride)) ts_astride) ts_along (list))
(each (lambda (x)
		(each (lambda (lean)
				(push ts_along (cat (doubles (n2d x) +double_0 (const (n2d -30))) (vec-norm (doubles (n2d lean) +double_0 +double_1)))))
			'(0.05 0.02 0.001 0.0001 -0.0001 -0.001 -0.02 -0.05)))
	'(50.0 49.9999 49.99 -49.99 -49.9999 -50.0))
(defq ts_got (cap (* (length ts_along) 6) (floats)))
(times (* (length ts_along) 6) (push ts_got +float_0))
(ts-run ts_met '() (length ts_along) (list ts_side
	(nest-sent (list (list ts_rows (nest-links ts_rows) (apply (const cat) (map (# (nest-thing (doubles (n2d %0) +double_0 +double_0) (const (doubles +double_0 +double_0 +double_0 +double_1)) 0 +double_1 (!))) '(50 -50))))
		(list (floats) (floats) (doubles)) (list (floats) (floats) (doubles))) (const (doubles (n2d 100) +double_0 (n2d 100))))
	(nums-convert (apply (const cat) ts_along) (floats)) ts_got))
(assert-eq "a ray all but along the side of a world that goes round meets what is astride it" 0
	(reduce (lambda (n (along &ignore)) (if (> (abs (- along (const (n2f 28)))) +float_1/10) (inc n) n)) (partition ts_got 6) 0))

;one that is met by its spans, against itself met by steps as far as it is off
(defun ts-both (shape n)
	; (ts-both shape num) -> (hits unlike leans)
	;of so many lines at it, how many meet it, how many not at the one place either way, and
	;how many are told another way out of it: a few, where one goes by an edge
	(defq stepped (cat shape) lines (floats) turn (quat-unit (doubles (ts-some 1) (ts-some 1) (ts-some 1) (ts-some 1))) hits 0 unlike 0 leans 0)
	(elem-set stepped +nest_shape_by (n2f +nest_by_steps))
	(defq sent (nest-sent (list (list (floats) (floats) (doubles)) (list (floats) (floats) (doubles))
		(progn (defq rows (nest-of (const (doubles (n2d -99) (n2d -99) (n2d -99) (n2d 99) (n2d 99) (n2d 99))))) (list rows (nest-links rows) (nest-thing (doubles +double_1 +double_2 +double_3) turn 0 +double_2 0))))))
	(times n
		(defq from (nums-scale (vec-norm (doubles (ts-some 1) (ts-some 1) (ts-some 1))) (const (n2d 40))))
		(each (# (push lines (n2f %0))) (cat from (vec-norm (nums-sub (doubles (ts-some 6) (ts-some 6) (ts-some 6)) from)))))
	(bind '(by_spans by_steps) (map (lambda (shape)
		(defq got (cap (* n 6) (floats)))
		(times (* n 6) (push got +float_0))
		(ts-run ts_met '() n (list shape sent lines got))
		(partition got 6)) (list shape stepped)))
	(each (lambda ((along id any x y z) (along2 id2 any2 x2 y2 z2))
			(when (>= along2 +float_0) (++ hits)
				(if (< (+ (* x x2) (* y y2) (* z z2)) (const (n2f 0.98))) (++ leans)))
			(if (or (/= id id2) (/= any any2) (> (abs (- along along2)) +float_1/10)) (++ unlike)))
		by_spans by_steps)
	(list hits unlike leans))

(defq ts_aside (quat-axis-angle (doubles +double_1 +double_0 +double_0) (* +double_pi +double_1/2)) ts_aslant (quat-axis-angle (doubles +double_0 +double_1 +double_0) (* +double_pi +double_1/4)))
(each (lambda ((name by shape))
	(bind '(hits unlike leans) (ts-both shape 400))
	(assert-list-eq (cat "met by its spans, it is where it is by steps, " name) (list by :t :t :t)
		(list (n2i (elem-get shape +nest_shape_by)) (> hits 40) (<= unlike 4) (<= leans (/ hits 20)))))
	(list
		(list "a vault, a slab with two rods out of it" +nest_by_spans (nest-solid (list (nest-shape (nest-part +nest_kind_box 1 '(6 4 6)))) (list (nest-shape (nest-part +nest_kind_rod 2 '(5 7) '(0 -4 0) :nil :nil ts_aside)
			(nest-part +nest_kind_rod 2 '(5 7) '(0 -4 0) :nil :nil (quat-axis-angle (doubles +double_0 +double_0 +double_1) (* +double_pi +double_1/2)))))))
		(list "a dome with an eye" +nest_by_spans (nest-solid (list (nest-shape (nest-part +nest_kind_ball 1 '(6)))) (list (nest-shape (nest-part +nest_kind_ball 2 '(5)) (nest-part +nest_kind_box 1 '(7 6 7) '(0 -6 0)) (nest-part +nest_kind_rod 3 '(2 4) '(0 5 0))))))
		(list "a pillar, a rod, two cones and a box" +nest_by_spans (nest-shape (nest-part +nest_kind_rod 1 '(2 4)) (nest-part +nest_kind_cone 2 '(4 1 2) '(0 -5 0)) (nest-part +nest_kind_cone 2 '(2 1 4) '(0 5 0)) (nest-part +nest_kind_box 3 '(4 0.5 4) '(0 6.5 0))))
		(list "a cone to a point, a wedge and an ellipsoid" +nest_by_spans (nest-shape (nest-part +nest_kind_cone 1 '(3 4 0) '(-3 0 0) :nil :nil ts_aside) (nest-part +nest_kind_wedge 2 '(2 3 4) '(4 0 0)) (nest-part +nest_kind_ellipsoid 3 '(2 4 1) '(0 3 3))))
		(list "what is in a box, a box turned in it, a ball and a rod" +nest_by_shared (nest-shape (nest-part +nest_kind_box 1 '(5 5 5)) (nest-part +nest_kind_box 2 '(5 5 5) '(0 0 0) +nest_join_both 0 ts_aslant)
			(nest-part +nest_kind_ball 3 '(6) '(1 0 0) +nest_join_both) (nest-part +nest_kind_rod 4 '(5.5 4.5) '(0 0 0) +nest_join_both)))))
(assert-list-eq "a ring, a round edge, and one part cut out of another are met by steps, as is a solid with a soft cut" (list +nest_by_steps +nest_by_steps +nest_by_steps +nest_by_steps)
	(map (# (n2i (elem-get %0 +nest_shape_by))) (list (nest-shape (nest-part +nest_kind_ring 1 '(4 1))) (nest-shape (nest-block 1 '(3 3 3) 1) (nest-part +nest_kind_ball 1 '(1)))
		(nest-shape (nest-part +nest_kind_box 1 '(3 3 3)) (nest-part +nest_kind_ball 1 '(1) '(0 0 0) +nest_join_cut))
		(nest-solid (list (nest-shape (nest-part +nest_kind_box 1 '(3 3 3)))) (list (nest-shape (nest-part +nest_kind_ball 1 '(2)))) 0 1))))

(defun ts-floats (some_of)
	; (ts-floats (num ...)) -> floats
	(apply (const floats) (map (const n2f) some_of)))

;what two blocks, one on the other, cover of a wide light, by rays that go up a fifth as fast as along
(defq ts_lets (ts-kernel (cat (shader-text "lib/nest/nest.shader") {
(defbuffer rays :float :read)
(defbuffer answers :float :write)
(defun main :void (:int i)
	(defq from (vec3 -100.0 (- (elem-get rays i) 20.0) 0.0) way (normalize (vec3 1.0 0.2 0.0)) things (int (:w (nest-four (* +nest_in_still +nest_run_size)))) covered 0.0)
	(for (n 0 2)
		(setq covered (+ covered (- 1.0 (:x (thing-lets from way (+ things (* n +nest_thing_size)) 0.0 500.0 0.02 0.0 0.2))))))
	(elem-set answers i covered))
}))
	ts_block (nest-shape (nest-part +nest_kind_box 1 '(8 8 8))) ts_pair (ts-floats '(-8 -8 -8 8 8 8 -8 8 -8 8 24 8)) ts_rows (nest-fit (apply (const nest-rows) (nest-cut ts_pair)) ts_pair)
	ts_none (list (floats) (floats) (doubles)) ts_unturned (doubles +double_1 +double_0 +double_0 +double_0)
	;where each is over the middle of the blocks: all the way up them, just in from the edge of the top one, and out past it
	ts_ups (ts-floats '(0 2 4 5 6 7 8 9 10 12 16 20 25.2 26)) ts_covers (ts-floats '(0 0 0 0 0 0 0 0 0 0 0 0 0 0))
	ts_two (nest-sent (list (list ts_rows (nest-links ts_rows)
	(cat (nest-thing (doubles +double_0 +double_0 +double_0) ts_unturned 0 +double_1 0) (nest-thing (doubles +double_0 (const (n2d 16)) +double_0) ts_unturned 0 +double_1 1))) ts_none ts_none)))
(ts-run ts_lets '() (length ts_ups) (list ts_block ts_two ts_ups ts_covers))
(assert-list-eq "no light comes by where two blocks meet, some does just in from an edge, and all of it out past that" '(:t :t :t) (list
	(not (some! (# (< %0 (const (n2f 0.99)))) (list ts_covers) :nil 0 -3))
	(< +float_1/10 (elem-get ts_covers -3) (const (n2f 0.6)))
	(< (last ts_covers) (const (n2f 0.001)))))
;and of one with a hollow in it, or that is round, met by its spans
(each (lambda ((name shape))
		(ts-run ts_lets '() (length ts_ups) (list shape ts_two ts_ups ts_covers))
		(assert-list-eq (cat "its edge is soft too, and it is all in the way further in, " name) '(:t :t)
			(list (< +float_0 (elem-get ts_covers -3) (const (n2f 0.6))) (> (elem-get ts_covers -5) (const (n2f 0.99))))))
	(list (list "a solid with a hollow" (nest-solid (list ts_block) (list (nest-shape (nest-part +nest_kind_box 1 '(4 4 4))))))
		(list "a rod" (nest-shape (nest-part +nest_kind_rod 1 '(8 8))))))
