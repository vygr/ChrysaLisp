;assures class/fixed
(report-header "Vector, Fixed & Double Edges: signs, rounding, in place results")
(defq +ve_1_5 1.5d +ve_m5_9 -5.9d +ve_m1_5 -1.5d +ve_1000 1000d)

; --- nums ---
(test-cases
	;wraps, as plain integer add does
	(nums-add (nums 9223372036854775807) (nums 1)) (nums -9223372036854775808)
	)

;the result can go to a given vector, even one of the inputs
(defq ve_a (nums 2 4) ve_b (nums 3 4))
(nums-add-scaled ve_a ve_b 3 ve_a)
(assert-true "nums-add-scaled in place" (eql ve_a (nums 11 16)))

;an empty vector has no sum or dot, and can not be added
(assert-error "nums-dot empty" (nums-dot (nums) (nums)) {(nums-dot nums nums) wrong_types})
(assert-error "nums-add empty" (nums-add (nums) (nums)) {(nums-add nums nums [nums]) wrong_types})
(assert-error "nums-add-scaled empty" (nums-add-scaled (nums) (nums) 2) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-add-scaled output short" (nums-add-scaled (nums 1 2) (nums 1 2) 2 (nums 0)) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-add-scaled output of another kind" (nums-add-scaled (nums 1 2) (nums 1 2) 2 (fixeds 0.0 0.0)) {(nums-add-scaled nums nums scale [nums]) wrong_types})
;no args at all: the method was taken from a first arg not there yet
(assert-error "nums-add of nothing" (nums-add) {(nums-add nums nums [nums]) wrong_types})
(assert-error "fixeds-frac of nothing" (fixeds-frac) {(fixeds-frac fixeds [fixeds]) wrong_types})
;a fixeds op of a nums: its method was read from past the nums vtable
(assert-error "fixeds-frac of a nums" (fixeds-frac (nums 1 2)) {(fixeds-frac fixeds [fixeds]) wrong_types})

; --- fixeds ---
; --- fixed point scalars ---
(test-cases
	(* 1.5 2.0) 3.0
	(/ -1.0 4.0) -0.25
;as with integers, the remainder takes the sign of the dividend
	(% -5.5 2.0) -1.5
	(neg 1.5) -1.5			(abs -1.5) 1.5
	(floor -1.5) -2.0
	(ceil -1.5) -1.0
	(frac -1.75) 0.25
	(ceil 2.0) 2.0
	(sqrt 4.0) 2.0			(sqrt 0.0) 0.0
	(sign -1.5) -1.0		(sign 0.0) 0.0
	(str -0.25) "-0.25000")

; --- conversions ---
(test-cases
	(n2q +ve_1_5) 1.5
	;n2i is the fastest conversion for each type, with no rounding mode, so
	;for a negative value with a fraction a fixed goes down, a double toward zero
	(n2i -5.9) -6 ;check off
	(n2i +ve_m5_9) -5
	;use floor or ceil first when the direction matters
	(n2i (floor +ve_m5_9)) -6
	(n2i (ceil -5.9)) -5
	(type-of 1.0) '(:num :fixed)
	(type-of 1d) '(:num :fixed :double))

(assert-list-eq "a num is no fixed, a double is one, a fixed is not" '(:t :t :t) (list
	(not (fixed? 1))
	(if (double? 1d) :t)
	(not (double? 1.0))))

; --- doubles ---
(test-cases
	(double-to-str +ve_1_5) "1.5"
	(double-to-str (exp +ve_1000)) "nan"
	(double-to-str (log 0d)) "nan"
	(double-to-str (- (exp +ve_1000) (exp +ve_1000))) "nan"
	(double-to-str (n2f (exp +ve_1000))) "nan"
	;a 0 with its sign set never came back from it
	(double-to-str (* -1d 0d)) "0.0"
	(double-to-str (neg 0d)) "0.0"
	(double-to-str (n2f (* -1d 0d))) "0.0"
	(n2q (str-to-double "")) 0.0)

;the first plus the second times a scale, in place
(defq ve_x (doubles 1d 2d 3d) ve_y (doubles 4d 5d 6d))
(nums-add-scaled ve_x ve_y -1d ve_x)
(assert-list-eq "nums-add-scaled doubles in place" (map (const n2i) ve_x) '(-3 -3 -3))

;nums-convert, every kind into every kind, each element as its scalar's
;own conversion has it: a fixed floored to an int, a double truncated
(defq ve_ns '(-2.5 -1 0 0.75 3)
	ve_kinds (list
		(apply (const nums) (map (# (n2i (n2d %0))) ve_ns))
		(apply (const fixeds) (map (const n2q) ve_ns))
		(apply (const doubles) (map (const n2d) ve_ns))
		(apply (const floats) (map (const n2f) ve_ns))))
(defun ve-shown (v) (map (# (n2q (n2d %0))) v))
(test-cases
	(ve-shown (nums-convert (second ve_kinds) (nums))) '(-3.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (third ve_kinds) (nums))) '(-2.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (elem-get ve_kinds 3) (fixeds))) '(-2.5 -1.0 0.0 0.75 3.0)
	(ve-shown (nums-convert (second ve_kinds) (floats))) '(-2.5 -1.0 0.0 0.75 3.0)
	(ve-shown (nums-convert (first ve_kinds) (doubles))) '(-2.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (third ve_kinds) (floats))) '(-2.5 -1.0 0.0 0.75 3.0))
(assert-error "nums-convert of a list" (nums-convert (list 1) (nums)) {(nums-convert src dst [signed]) wrong_types})

;a macro that uses an argument more than once works it out the once
(import "lib/math/vector.inc")
(defq ve_calls 0 ve_v (doubles 3d 4d 0d) ve_up (doubles 0d 1d 0d)
	ve_once (lambda (v) (++ ve_calls) v))
(assert-true "norm of an expression" (eql (str (vec-norm (ve_once ve_v))) (str (vec-scale ve_v (recip 5d)))))
(assert-true "norm into an out" (eql (vec-norm (ve_once ve_v) (cat ve_v)) (vec-norm ve_v)))
(assert-eq "length squared" 25d (vec-length-squared (ve_once ve_v)))
(assert-true "reflect" (eql (str (vec-reflect (ve_once ve_v) (ve_once ve_up))) (str (doubles 3d -4d 0d))))
(assert-eq "each the once" 5 ve_calls)

;the cross product, native, of each kind of vector, a vector of its kind:
;of two vec3s, of a run of them, into an out and in place
(defq ve_x (doubles 1d 0d 0d) ve_y (doubles 0d 1d 0d)
	ve_z (doubles 0d 0d 1d) ve_cross_sig {(nums-cross nums nums [nums]) wrong_types})
(assert-true "a run of two" (eql (nums-cross (cat ve_x ve_y) (cat ve_y ve_x)) (doubles 0d 0d 1d 0d 0d -1d)))
(assert-list-eq "x cross y in place, its first, and its second" '(:t :t) (list
	(eql (vec-cross-3d (defq ve_in (cat ve_x)) ve_y ve_in) ve_z)
	(eql (vec-cross-3d ve_x (defq ve_in (cat ve_y)) ve_in) ve_z)))
(assert-list-eq "of nums, of fixeds, each product shifted down" '(:t :t) (list
	(eql (nums-cross (nums 1 2 3) (nums 4 5 6)) (nums -3 6 -3))
	(eql (nums-cross (fixeds 1.5 0.0 0.0) (fixeds 0.0 2.5 0.0)) (fixeds 0.0 0.0 3.75))))
(assert-true "of floats" (eql (nums-cross (floats 1f 2f 3f) (floats 4f 5f 6f))
	(floats -3f 6f -3f)))
(assert-error "vec3s of two numbers" (nums-cross ve_x (doubles 1d 0d)) ve_cross_sig)
(assert-error "a run not whole vec3s" (nums-cross (cat ve_x ve_x) (cat ve_x (doubles 1d 0d))) ve_cross_sig)
(assert-error "of two kinds" (nums-cross ve_x (floats 1f 1f 1f)) ve_cross_sig)
(assert-error "an out too short" (nums-cross ve_x ve_y (doubles 1d)) ve_cross_sig)
(assert-error "an out of another kind" (nums-cross ve_x ve_y (floats 1f 1f 1f)) ve_cross_sig)

;numbers of a nums by their places, and those a mask keeps
(defq ve_src (nums 7 -3 0 9) ve_at_sig {(nums-gather src at) wrong_types} ve_keep_sig {(nums-keep src mask) wrong_types})
(assert-true "each place looked up, in any order and again" (eql (nums-gather ve_src (nums 3 0 0 1)) (nums 9 7 7 -3)))
(assert-true "no places, no numbers" (eql (nums-gather ve_src (nums)) (nums)))
(assert-error "a place past the end" (nums-gather ve_src (nums 0 4)) ve_at_sig)
(assert-error "or before the first" (nums-gather ve_src (nums -1)) ve_at_sig)
(assert-true "kept where the mask is not 0" (eql (nums-keep ve_src (nums 1 0 -5 2)) (nums 7 0 9)))
(assert-true "none kept" (eql (nums-keep ve_src (nums 0 0 0 0)) (nums)))
(assert-error "a mask of another length" (nums-keep ve_src (nums 1 0)) ve_keep_sig)
(assert-error "a mask of doubles" (nums-keep ve_src (doubles 1d 1d 1d 1d)) ve_keep_sig)

;a vector of length 1, or a copy of another where it has none; and the
;place part of the way from one to another
(assert-true "unit" (eql (vec-unit ve_v ve_up) (vec-norm ve_v)))
(assert-true "unit of none, the other" (eql (vec-unit (doubles 0d 0d 0d) ve_up) ve_up))
(assert-true "a copy of it" (nql (weak-ref (vec-unit (doubles 0d 0d 0d) ve_up)) (weak-ref ve_up)))
(assert-true "lerp a quarter" (eql (vec-lerp ve_x ve_y 0.25d) (doubles 0.75d 0.25d 0d)))
(assert-true "lerp into its own first" (eql (vec-lerp (defq ve_in (cat ve_x)) ve_y 0.25d ve_in) (vec-lerp ve_x ve_y 0.25d)))

;a ball points are in: the middle of their box, out to the furthest
(defq ve_ball (vec-bounds-ball (doubles 0d 0d 0d 4d 0d 0d
	2d 3d 0d)))
(assert-list-eq "its middle the box's, out to the furthest" '(:t :t) (list
	(if (every (const =) (first ve_ball) (doubles 2d 1.5d 0d)) :t)
	(= (second ve_ball) 2.5d)))

;the natives of points a stride apart, lib/math/lisp.vp: of three points,
;two numbers more each, their mean and moments, extents, furthest and ball
(defq ve_pts (doubles 0d 0d 0d 1d 1d
	4d 0d 0d 1d 1d
	2d 3d 0d 1d 1d))
(defq ve_m (vec-moments ve_pts 5 (fill (doubles) 12 0d)))
(assert-list-eq "the mean of the places, the moments round it, x x the spread of x, x y and y x the same" '(:t :t :t) (list
	(if (every (const =) (slice ve_m 0 3) (doubles 2d 1d 0d)) :t)
	(= (elem-get ve_m 3) 8d)
	(= (elem-get ve_m 4) (elem-get ve_m 6))))
(defq ve_e (vec-extents ve_pts 5 (doubles 1d 0d 0d 0d 1d 0d
	0d 0d 1d) (fill (doubles) 6 0d)))
(assert-true "the least and most each way" (every (const =) ve_e
	(doubles 0d 0d 0d 4d 3d 0d)))
(assert-true "the furthest from a place, squared" (= (vec-far ve_pts 5 (doubles 0d 0d 0d)) 16d))
(assert-true "Ritter's ball holds them all"
	(every (lambda (i) (<= (vec-length (vec-sub (slice ve_pts (* i 5) (+ (* i 5) 3)) (first (vec-bounds-sphere ve_pts 5))))
			(+ (second (vec-bounds-sphere ve_pts 5)) (const (/ 1d 1000000d)))))
		'(0 1 2)))
;each refuses what is not whole points, a stride under 3, an out too short
(assert-error "a stride under three" (vec-moments ve_pts 2 (fill (doubles) 12 0d)) {wrong_types})
(assert-error "not whole points" (vec-far ve_pts 4 (doubles 0d 0d 0d)) {wrong_types})
(assert-error "none" (vec-ritter (doubles) 3 (fill (doubles) 4 0d)) {wrong_types})
(assert-error "an out too short" (vec-extents ve_pts 5 ve_pts (fill (doubles) 5 0d)) {wrong_types})
(assert-error "axes too few" (vec-extents ve_pts 5 (doubles 1d) (fill (doubles) 6 0d)) {wrong_types})
(undef (env) 've_pts 've_m 've_e)

;a line and a box: how far along its way it goes in and comes out, 0 if it
;starts in it, nothing if it is off to a side or behind
(defq tr_lo (doubles -1d -1d -1d) tr_hi (doubles 1d 1d 1d) tr_x (doubles 1d 0d 0d))
(assert-list-eq "a line goes into a box and out" (list 4d 6d) (ray-span (doubles -5d 0d 0d) tr_x tr_lo tr_hi))
(assert-list-eq "from in it, at once" (list 0d 1d) (ray-span (doubles 0d 0d 0d) tr_x tr_lo tr_hi))
(assert-true "to a side of it, never" (not (ray-span (doubles -5d 2d 0d) tr_x tr_lo tr_hi)))
(assert-true "behind, never" (not (ray-span (doubles 5d 0d 0d) tr_x tr_lo tr_hi)))
(assert-true "a line of no way at all meets none" (not (ray-box (doubles 0d 0d 0d) (doubles 0d 0d 0d) tr_lo tr_hi 3d)))

;a line and a ball: the near side of it, none by it, behind, too far, or
;from in it
(defq tr_from (doubles 0d 0d 0d) tr_ball (doubles 10d 0d 0d))
(assert-eq "a ball met at its near side" 8d (ray-ball tr_from tr_x tr_ball 2d 10d))
(assert-eq "just touched, at its side" 10d (ray-ball (doubles 0d 2d 0d) tr_x tr_ball 2d 10d))
(assert-list-eq "not by it, behind, past how far it goes, nor from in it" '(:nil :nil :nil :nil)
	(list (ray-ball (doubles 0d 3d 0d) tr_x tr_ball 2d 10d)
		(ray-ball tr_from (nums-scale tr_x -1d) tr_ball 2d 10d)
		(ray-ball tr_from tr_x tr_ball 2d 5d)
		(ray-ball tr_ball tr_x tr_ball 2d 10d)))
(assert-list-eq "off a box's face, its corner, and in it" (list 2d 3d 0d)
	(map (# (vec-dist-to-box %0 tr_lo tr_hi)) (list (doubles 0d 3d 0d) (doubles 2d 3d 3d) (doubles 0.5d 0d 1d))))

;the three as Lisp has them, that the natives are to be the same as, to the
;bit, of lines most of them aimed near what they are to meet
(import "lib/math/random.inc")
(defun tr-box (from way lo hi most)
	; (tr-box from way lo hi most) -> :nil | along
	(and (defq span (ray-span from way lo hi)) (<= (first span) most) (first span)))
(defun tr-round (from way mid r most)
	; (tr-round from way mid r most) -> :nil | along
	(defq to (nums-sub mid from) near (nums-dot to way) in (- (* r r) (- (nums-dot to to) (* near near))))
	(and (>= in 0d) (<= 0d (defq along (- near (sqrt in))) most) along))
(defun tr-off (p lo hi)
	; (tr-off p lo hi) -> length
	(vec-dist p (vec-clamp p lo hi)))
(defq tr_seed 11)
(defun tr-some (n)
	; (tr-some num) -> doubles
	;a place up to so far each way, in quarters, so that some are on a side
	(apply (const doubles) (map (lambda (_) (/ (n2d (- (% (>> (setq tr_seed (rnd-hash-next tr_seed)) 8) (* n 8)) (* n 4))) 4d)) '(0 1 2))))
(defq tr_met (list 0 0) tr_unlike (list))
(times 600
	(defq from (tr-some 6) a (tr-some 3) b (tr-some 3) lo (nums-min a b) hi (nums-max a b) r (abs (first (tr-some 3)))
		way (nums-sub (tr-some 2) from) long (vec-length way) way (if (> long 0d) (nums-scale way (/ 1d long)) way)
		want (list (tr-box from way lo hi 8d) (tr-round from way a r 8d) (tr-off from lo hi))
		got (list (ray-box from way lo hi 8d) (ray-ball from way a r 8d) (vec-dist-to-box from lo hi)))
	(each (# (if (elem-get want %0) (elem-set tr_met %0 (inc (elem-get tr_met %0))))) '(0 1))
	(unless (every (# (if (and %0 %1) (= %0 %1) (eql %0 %1))) want got) (push tr_unlike (list from way lo hi r want got))))
(assert-list-eq "a native of each is as the Lisp of it" '() tr_unlike)
(assert-true "with a good part of them met, and a good part not" (every (# (< 100 %0 500)) tr_met))
(each (# (assert-error (cat "no answer for " (first %0)) (apply (second %0) (rest (rest %0))) {wrong_types}))
	(list (list "a line from two numbers" ray-box (doubles 0d 0d) tr_x tr_lo tr_hi 1d)
		(list "a box of whole numbers" ray-box tr_from tr_x (nums 0 0 0) tr_hi 1d)
		(list "a ball of no size said" ray-ball tr_from tr_x tr_ball 1d)
		(list "half a box" vec-dist-to-box tr_from tr_lo) (list "a place that is a list" vec-dist-to-box '(0 0 0) tr_lo tr_hi)))
