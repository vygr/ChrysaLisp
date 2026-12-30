;assures class/fixed
(report-header "Vector, Fixed & Double Edges: signs, rounding, in place results")
(import "lib/consts/numbers.inc")
(defq +ve_1_5 (n2d 1.5) +ve_m5_9 (n2d -5.9) +ve_m1_5 (n2d -1.5) +ve_1000 (n2d 1000))

; --- nums ---
(test-cases
	(nums-add (nums 1 2) (nums 3 4)) (nums 4 6)
	;wraps, as plain integer add does
	(nums-add (nums 9223372036854775807) (nums 1)) (nums -9223372036854775808)
	(nums-sub (nums 1 2) (nums 3 4)) (nums -2 -2)
	(nums-mul (nums -1 2) (nums 3 -4)) (nums -3 -8)
	(nums-div (nums 7 -7) (nums 2 2)) (nums 3 -3)
	(nums-mod (nums 7 -7) (nums 2 2)) (nums 1 -1)
	(nums-min (nums 1 5) (nums 3 4)) (nums 1 4)
	(nums-max (nums 1 5) (nums 3 4)) (nums 3 5)
	(nums-abs (nums -1 0 1)) (nums 1 0 1)
	(nums-sum (nums 5)) 5
	(nums-dot (nums 1 2) (nums 3 4)) 11
	(nums-scale (nums 1 2) 3) (nums 3 6)
	(nums-scale (nums 1 2) 0) (nums 0 0)
	(nums-add-scaled (nums 1 2) (nums 3 4) 2) (nums 7 10)
	(nums-add-scaled (nums 1 2) (nums 3 4) -1) (nums -2 -2)
	(length (nums)) 0)

;the result can go to a given vector, even one of the inputs
(defq ve_a (nums 1 2) ve_b (nums 3 4) ve_out (nums 0 0))
(nums-add ve_a ve_b ve_out)
(assert-true "nums-add into output" (eql ve_out (nums 4 6)))
(nums-add ve_a ve_a ve_a)
(assert-true "nums-add in place" (eql ve_a (nums 2 4)))
(nums-add-scaled ve_a ve_b 3 ve_a)
(assert-true "nums-add-scaled in place" (eql ve_a (nums 11 16)))


;an empty vector has no sum or dot, and can not be added
(assert-error "nums-sum empty" (nums-sum (nums)) {(nums-sum nums) wrong_types})
(assert-error "nums-sum empty fixeds" (nums-sum (fixeds)) {(nums-sum nums) wrong_types})
(assert-error "nums-dot empty" (nums-dot (nums) (nums)) {(nums-dot nums nums) wrong_types})
(assert-error "nums-add empty" (nums-add (nums) (nums)) {(nums-add nums nums [nums]) wrong_types})
(assert-error "nums-add-scaled empty" (nums-add-scaled (nums) (nums) 2) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-add-scaled second short" (nums-add-scaled (nums 1 2) (nums 1) 2) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-add-scaled output short" (nums-add-scaled (nums 1 2) (nums 1 2) 2 (nums 0)) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-add-scaled output of another kind" (nums-add-scaled (nums 1 2) (nums 1 2) 2 (fixeds 0.0 0.0)) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "nums-scale output of another kind" (nums-scale (nums 1 2) 2 (fixeds 0.0 0.0)) {(nums-scale nums scale [nums]) wrong_types})
;no args at all: the method was taken from a first arg not there yet
(assert-error "nums-add of nothing" (nums-add) {(nums-add nums nums [nums]) wrong_types})
(assert-error "nums-abs of nothing" (nums-abs) {(nums-abs nums [nums]) wrong_types})
(assert-error "fixeds-frac of nothing" (fixeds-frac) {(fixeds-frac fixeds [fixeds]) wrong_types})
;a fixeds op of a nums: its method was read from past the nums vtable
(assert-error "fixeds-frac of a nums" (fixeds-frac (nums 1 2)) {(fixeds-frac fixeds [fixeds]) wrong_types})
(assert-error "fixeds-floor of a nums" (fixeds-floor (nums 1 2)) {(fixeds-floor fixeds [fixeds]) wrong_types})
(assert-error "fixeds-ceil of a nums" (fixeds-ceil (nums 1 2)) {(fixeds-ceil fixeds [fixeds]) wrong_types})

; --- fixeds ---
(test-cases
	(nums-add-scaled (fixeds 1.0 2.0) (fixeds 0.5 0.25) 2.0) (fixeds 2.0 2.5)
	(nums-add-scaled (fixeds 1.0) (fixeds 0.5) -1.5) (fixeds 0.25))

; --- fixed point scalars ---
(test-cases
	(+ 1.5 2.25) 3.75		(- 1.5 2.25) -0.75
	(* 1.5 2.0) 3.0
	(/ 1.0 4.0) 0.25		(/ -1.0 4.0) -0.25
	;as with integers, the remainder takes the sign of the dividend
	(% 5.5 2.0) 1.5			(% -5.5 2.0) -1.5
	(neg 1.5) -1.5			(abs -1.5) 1.5
	(floor 1.5) 1.0			(floor -1.5) -2.0
	(ceil 1.5) 2.0			(ceil -1.5) -1.0
	(frac 1.75) 0.75		(frac -1.75) 0.25
	(floor 2.0) 2.0			(ceil 2.0) 2.0			(frac 2.0) 0.0
	(sqrt 4.0) 2.0			(sqrt 0.0) 0.0
	(sign -1.5) -1.0		(sign 0.0) 0.0
	(min 1.5 -2.5) -2.5		(max 1.5 -2.5) 1.5
	(= 1.0 1.0) :t			(< 1.0 1.5) :t
	(str 1.5) "1.50000"		(str -0.25) "-0.25000")

; --- conversions ---
(test-cases
	(n2i 1.0) 1				(n2i 5.9) 5 ;check off
	(n2q 2) 2.0				(n2q -2) -2.0 ;check off
	(n2i (n2q 7)) 7 ;check off
	(n2q +ve_1_5) 1.5
	(n2i +ve_1_5) 1
	;n2i is the fastest conversion for each type, with no rounding mode, so
	;for a negative value with a fraction a fixed goes down, a double toward zero
	(n2i -5.9) -6 ;check off
	(n2i +ve_m5_9) -5
	;use floor or ceil first when the direction matters
	(n2i (floor -5.9)) -6
	(n2i (floor +ve_m5_9)) -6
	(n2i (ceil -5.9)) -5
	(n2i (ceil +ve_m5_9)) -5
	(n2i -5.0) -5 ;check off
	(n2i +double_-5) -5
	(type-of 1.0) '(:num :fixed)
	(type-of +double_1) '(:num :fixed :double))

(assert-true "fixed? fixed" (fixed? 1.0))
(assert-true "fixed? num" (not (fixed? 1)))
(assert-true "double? double" (double? +double_1))
(assert-true "double? fixed" (not (double? 1.0)))
(assert-true "num? double" (num? +double_1))

; --- doubles ---
(test-cases
	(n2i (+ +double_1 +double_2)) 3
	(n2i (* +double_3 +double_4)) 12
	(n2q (/ +double_1 +double_4)) 0.25
	(n2i (neg +double_5)) -5
	(n2q (abs +ve_m1_5)) 1.5
	(n2q (sqrt +double_4)) 2.0
	(n2q (floor +ve_m1_5)) -2.0
	(n2q (ceil +ve_m1_5)) -1.0
	(n2q (frac (const (n2d 1.75)))) 0.75
	(n2q (recip +double_4)) 0.25
	(< +double_1 +double_2) :t
	(= +double_1 +double_1) :t
	(eql +ve_1_5 +ve_1_5) :t
	(double-to-str +ve_1_5) "1.5"
	(double-to-str (exp +ve_1000)) "nan"
	(double-to-str (log +double_0)) "nan"
	(double-to-str (- (exp +ve_1000) (exp +ve_1000))) "nan"
	(double-to-str (n2f (exp +ve_1000))) "nan"
	;a 0 with its sign set never came back from it
	(double-to-str (* +double_-1 +double_0)) "0.0"
	(double-to-str (neg +double_0)) "0.0"
	(double-to-str (n2f (* +double_-1 +double_0))) "0.0"
	(n2q (str-to-double "1.5")) 1.5
	(n2q (str-to-double "-0.25")) -0.25
	(n2q (str-to-double "1e2")) 100.0
	(n2q (str-to-double "0")) 0.0
	(n2q (str-to-double "")) 0.0
	(n2q (sin 0.0)) 0.0
	(n2q (cos 0.0)) 1.0)

;the dot and sum by four running sums, a block of four, the rest, and none
;but the rest, whole numbers so the order of the adds can not show
(defq ve_d9 (apply (const doubles) (map! (# (n2d (inc (!)))) '() 0 9))
	ve_r9 (apply (const doubles) (map! (# (n2d (- 9 (!)))) '() 0 9)))
(test-cases
	(n2i (nums-sum ve_d9)) 45
	(n2i (nums-sum (slice ve_d9 0 4))) 10
	(n2i (nums-sum (slice ve_d9 0 3))) 6
	(n2i (nums-dot ve_d9 ve_r9)) 165
	(n2i (nums-dot (slice ve_d9 0 8) (slice ve_r9 0 8))) 156
	(n2i (nums-dot (slice ve_d9 0 1) (slice ve_r9 0 1))) 9)

;the first plus the second times a scale, as a scale then an add, in place
(defq ve_x (doubles +double_1 +double_2 +double_3) ve_y (doubles +double_4 +double_5 +double_6))
(assert-list-eq "nums-add-scaled doubles"
	(map (const n2i) (nums-add-scaled ve_x ve_y +double_2)) '(9 12 15))
(assert-true "nums-add-scaled doubles same as scale then add"
	(eql (nums-add-scaled ve_x ve_y (const (n2d 0.375))) (nums-add ve_x (nums-scale ve_y (const (n2d 0.375))))))
(nums-add-scaled ve_x ve_y +double_-1 ve_x)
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
(each (lambda (src)
		(each (lambda (dst)
				(defq ve_out (nums-convert src (slice dst 0 0)))
				(assert-true "nums-convert keeps its kind" (eql (type-of ve_out) (type-of dst)))
				(assert-eq "nums-convert length" 5 (length ve_out)))
			ve_kinds))
	ve_kinds)
(test-cases
	(ve-shown (nums-convert (second ve_kinds) (nums))) '(-3.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (third ve_kinds) (nums))) '(-2.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (elem-get ve_kinds 3) (fixeds))) '(-2.5 -1.0 0.0 0.75 3.0)
	(ve-shown (nums-convert (second ve_kinds) (floats))) '(-2.5 -1.0 0.0 0.75 3.0)
	(ve-shown (nums-convert (first ve_kinds) (doubles))) '(-2.0 -1.0 0.0 0.0 3.0)
	(ve-shown (nums-convert (third ve_kinds) (floats))) '(-2.5 -1.0 0.0 0.75 3.0))
(assert-eq "nums-convert into a longer, made the source's length" 2
	(length (nums-convert (floats +float_1 +float_2) (doubles +double_9 +double_9 +double_9))))
(assert-error "nums-convert of a list" (nums-convert (list 1) (nums)) {(nums-convert src dst [signed]) wrong_types})

;a macro that uses an argument more than once works it out the once
(import "lib/math/vector.inc")
(defq ve_calls 0 ve_v (doubles +double_3 +double_4 +double_0) ve_up (doubles +double_0 +double_1 +double_0)
	ve_once (lambda (v) (++ ve_calls) v))
(assert-true "norm of an expression" (eql (str (vec-norm (ve_once ve_v))) (str (vec-scale ve_v (recip +double_5)))))
(assert-eq "worked out once" 1 ve_calls)
(assert-true "norm into an out" (eql (vec-norm (ve_once ve_v) (cat ve_v)) (vec-norm ve_v)))
(assert-eq "length squared" (const (n2d 25)) (vec-length-squared (ve_once ve_v)))
(assert-true "reflect" (eql (str (vec-reflect (ve_once ve_v) (ve_once ve_up))) (str (doubles +double_3 +double_-4 +double_0))))
(assert-eq "each the once" 5 ve_calls)

;the cross product, native, of each kind of vector, a vector of its kind:
;of two vec3s, of a run of them, into an out and in place
(defq ve_x (doubles +double_1 +double_0 +double_0) ve_y (doubles +double_0 +double_1 +double_0)
	ve_z (doubles +double_0 +double_0 +double_1) ve_cross_sig {(nums-cross nums nums [nums]) wrong_types})
(assert-true "x cross y is z" (eql (vec-cross-3d ve_x ve_y) ve_z))
(assert-true "a run of two" (eql (nums-cross (cat ve_x ve_y) (cat ve_y ve_x)) (doubles +double_0 +double_0 +double_1 +double_0 +double_0 +double_-1)))
(assert-true "into an out" (eql (vec-cross-3d ve_x ve_y (cat ve_x)) ve_z))
(assert-true "in place, its first" (eql (vec-cross-3d (defq ve_in (cat ve_x)) ve_y ve_in) ve_z))
(assert-true "in place, its second" (eql (vec-cross-3d ve_x (defq ve_in (cat ve_y)) ve_in) ve_z))
(assert-true "of nums" (eql (nums-cross (nums 1 2 3) (nums 4 5 6)) (nums -3 6 -3)))
(assert-true "of fixeds, each product shifted down" (eql (nums-cross (fixeds 1.5 0.0 0.0) (fixeds 0.0 2.5 0.0)) (fixeds 0.0 0.0 3.75)))
(assert-true "of floats" (eql (nums-cross (floats +float_1 +float_2 +float_3) (floats +float_4 +float_5 +float_6))
	(floats +float_-3 +float_6 +float_-3)))
(assert-error "vec3s of two numbers" (nums-cross ve_x (doubles +double_1 +double_0)) ve_cross_sig)
(assert-error "a run not whole vec3s" (nums-cross (cat ve_x ve_x) (cat ve_x (doubles +double_1 +double_0))) ve_cross_sig)
(assert-error "of two kinds" (nums-cross ve_x (floats +float_1 +float_1 +float_1)) ve_cross_sig)
(assert-error "an out too short" (nums-cross ve_x ve_y (doubles +double_1)) ve_cross_sig)
(assert-error "an out of another kind" (nums-cross ve_x ve_y (floats +float_1 +float_1 +float_1)) ve_cross_sig)
(assert-error "a list" (nums-cross ve_x (list 1 2 3)) ve_cross_sig)

;numbers of a nums by their places, and those a mask keeps
(defq ve_src (nums 7 -3 0 9) ve_at_sig {(nums-gather src at) wrong_types} ve_keep_sig {(nums-keep src mask) wrong_types})
(assert-true "each place looked up, in any order and again" (eql (nums-gather ve_src (nums 3 0 0 1)) (nums 9 7 7 -3)))
(assert-true "no places, no numbers" (eql (nums-gather ve_src (nums)) (nums)))
(assert-error "a place past the end" (nums-gather ve_src (nums 0 4)) ve_at_sig)
(assert-error "or before the first" (nums-gather ve_src (nums -1)) ve_at_sig)
(assert-true "kept where the mask is not 0" (eql (nums-keep ve_src (nums 1 0 -5 2)) (nums 7 0 9)))
(assert-true "none kept" (eql (nums-keep ve_src (nums 0 0 0 0)) (nums)))
(assert-true "none to keep" (eql (nums-keep (nums) (nums)) (nums)))
(assert-error "a mask of another length" (nums-keep ve_src (nums 1 0)) ve_keep_sig)
(assert-error "a mask of doubles" (nums-keep ve_src (doubles +double_1 +double_1 +double_1 +double_1)) ve_keep_sig)

;a vector of length 1, or a copy of another where it has none; and the
;place part of the way from one to another
(assert-true "unit" (eql (vec-unit ve_v ve_up) (vec-norm ve_v)))
(assert-true "unit of none, the other" (eql (vec-unit (doubles +double_0 +double_0 +double_0) ve_up) ve_up))
(assert-true "a copy of it" (nql (weak-ref (vec-unit (doubles +double_0 +double_0 +double_0) ve_up)) (weak-ref ve_up)))
(assert-true "lerp a quarter" (eql (vec-lerp ve_x ve_y +double_1/4) (doubles (const (n2d 0.75)) +double_1/4 +double_0)))
(assert-true "lerp into its own first" (eql (vec-lerp (defq ve_in (cat ve_x)) ve_y +double_1/4 ve_in) (vec-lerp ve_x ve_y +double_1/4)))

;a ball points are in: the middle of their box, out to the furthest
(defq ve_ball (vec-bounds-ball (doubles +double_0 +double_0 +double_0 +double_4 +double_0 +double_0
	+double_2 +double_3 +double_0)))
(assert-true "its middle the box's" (every (const =) (first ve_ball) (doubles +double_2 (const (n2d 1.5)) +double_0)))
(assert-true "out to the furthest" (= (second ve_ball) (const (n2d 2.5))))

;the natives of points a stride apart, lib/math/lisp.vp: of three points,
;two numbers more each, their mean and moments, extents, furthest and ball
(defq ve_pts (doubles +double_0 +double_0 +double_0 +double_1 +double_1
	+double_4 +double_0 +double_0 +double_1 +double_1
	+double_2 +double_3 +double_0 +double_1 +double_1))
(defq ve_m (vec-moments ve_pts 5 (fill (doubles) 12 +double_0)))
(assert-true "the mean of the places" (every (const =) (slice ve_m 0 3) (doubles +double_2 +double_1 +double_0)))
(assert-true "the moments round it, x x the spread of x" (= (elem-get ve_m 3) +double_8))
(assert-true "x y and y x the same" (= (elem-get ve_m 4) (elem-get ve_m 6)))
(defq ve_e (vec-extents ve_pts 5 (doubles +double_1 +double_0 +double_0 +double_0 +double_1 +double_0
	+double_0 +double_0 +double_1) (fill (doubles) 6 +double_0)))
(assert-true "the least and most each way" (every (const =) ve_e
	(doubles +double_0 +double_0 +double_0 +double_4 +double_3 +double_0)))
(assert-true "the furthest from a place, squared" (= (vec-far ve_pts 5 (doubles +double_0 +double_0 +double_0)) (const (n2d 16))))
(assert-true "Ritter's ball holds them all"
	(every (lambda (i) (<= (vec-length (vec-sub (slice ve_pts (* i 5) (+ (* i 5) 3)) (first (vec-bounds-sphere ve_pts 5))))
			(+ (second (vec-bounds-sphere ve_pts 5)) (const (/ +double_1 (n2d 1000000))))))
		'(0 1 2)))
;each refuses what is not whole points, a stride under 3, an out too short
(assert-error "a stride under three" (vec-moments ve_pts 2 (fill (doubles) 12 +double_0)) {wrong_types})
(assert-error "not whole points" (vec-far ve_pts 4 (doubles +double_0 +double_0 +double_0)) {wrong_types})
(assert-error "none" (vec-ritter (doubles) 3 (fill (doubles) 4 +double_0)) {wrong_types})
(assert-error "an out too short" (vec-extents ve_pts 5 ve_pts (fill (doubles) 5 +double_0)) {wrong_types})
(assert-error "axes too few" (vec-extents ve_pts 5 (doubles +double_1) (fill (doubles) 6 +double_0)) {wrong_types})
(undef (env) 've_pts 've_m 've_e)

;a line and a box: how far along its way it goes in and comes out, 0 if it
;starts in it, nothing if it is off to a side or behind
(defq tr_lo (doubles +double_-1 +double_-1 +double_-1) tr_hi (doubles +double_1 +double_1 +double_1) tr_x (doubles +double_1 +double_0 +double_0))
(assert-list-eq "a line goes into a box and out" (list +double_4 +double_6) (ray-span (doubles +double_-5 +double_0 +double_0) tr_x tr_lo tr_hi))
(assert-list-eq "from in it, at once" (list +double_0 +double_1) (ray-span (doubles +double_0 +double_0 +double_0) tr_x tr_lo tr_hi))
(assert-true "to a side of it, never" (not (ray-span (doubles +double_-5 +double_2 +double_0) tr_x tr_lo tr_hi)))
(assert-true "behind, never" (not (ray-span (doubles +double_5 +double_0 +double_0) tr_x tr_lo tr_hi)))
(assert-eq "met before so far" +double_4 (ray-box (doubles +double_-5 +double_0 +double_0) tr_x tr_lo tr_hi +double_10))
(assert-true "or not, if further" (not (ray-box (doubles +double_-5 +double_0 +double_0) tr_x tr_lo tr_hi +double_3)))
(assert-true "a line of no way at all meets none" (not (ray-box (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0) tr_lo tr_hi +double_3)))

;a line and a ball: the near side of it, none by it, behind, too far, or
;from in it
(defq tr_from (doubles +double_0 +double_0 +double_0) tr_ball (doubles +double_10 +double_0 +double_0))
(assert-eq "a ball met at its near side" +double_8 (ray-ball tr_from tr_x tr_ball +double_2 +double_10))
(assert-eq "just touched, at its side" +double_10 (ray-ball (doubles +double_0 +double_2 +double_0) tr_x tr_ball +double_2 +double_10))
(assert-list-eq "not by it, behind, past how far it goes, nor from in it" '(:nil :nil :nil :nil)
	(list (ray-ball (doubles +double_0 +double_3 +double_0) tr_x tr_ball +double_2 +double_10)
		(ray-ball tr_from (nums-scale tr_x +double_-1) tr_ball +double_2 +double_10)
		(ray-ball tr_from tr_x tr_ball +double_2 +double_5)
		(ray-ball tr_ball tr_x tr_ball +double_2 +double_10)))
(assert-list-eq "off a box's face, its corner, and in it" (list +double_2 +double_3 +double_0)
	(map (# (vec-dist-to-box %0 tr_lo tr_hi)) (list (doubles +double_0 +double_3 +double_0) (doubles +double_2 +double_3 +double_3) (doubles +double_1/2 +double_0 +double_1))))

;the three as Lisp has them, that the natives are to be the same as, to the
;bit, of lines most of them aimed near what they are to meet
(import "lib/math/random.inc")
(defun tr-box (from way lo hi most)
	; (tr-box from way lo hi most) -> :nil | along
	(and (defq span (ray-span from way lo hi)) (<= (first span) most) (first span)))
(defun tr-round (from way mid r most)
	; (tr-round from way mid r most) -> :nil | along
	(defq to (nums-sub mid from) near (nums-dot to way) in (- (* r r) (- (nums-dot to to) (* near near))))
	(and (>= in +double_0) (<= +double_0 (defq along (- near (sqrt in))) most) along))
(defun tr-off (p lo hi)
	; (tr-off p lo hi) -> length
	(vec-dist p (vec-clamp p lo hi)))
(defq tr_seed 11)
(defun tr-some (n)
	; (tr-some num) -> doubles
	;a place up to so far each way, in quarters, so that some are on a side
	(apply (const doubles) (map (lambda (_) (/ (n2d (- (% (>> (setq tr_seed (rnd-hash-next tr_seed)) 8) (* n 8)) (* n 4))) +double_4)) '(0 1 2))))
(defq tr_met (list 0 0) tr_unlike (list))
(times 600
	(defq from (tr-some 6) a (tr-some 3) b (tr-some 3) lo (nums-min a b) hi (nums-max a b) r (abs (first (tr-some 3)))
		way (nums-sub (tr-some 2) from) long (vec-length way) way (if (> long +double_0) (nums-scale way (/ +double_1 long)) way)
		want (list (tr-box from way lo hi +double_8) (tr-round from way a r +double_8) (tr-off from lo hi))
		got (list (ray-box from way lo hi +double_8) (ray-ball from way a r +double_8) (vec-dist-to-box from lo hi)))
	(each (# (if (elem-get want %0) (elem-set tr_met %0 (inc (elem-get tr_met %0))))) '(0 1))
	(unless (every (# (if (and %0 %1) (= %0 %1) (eql %0 %1))) want got) (push tr_unlike (list from way lo hi r want got))))
(assert-list-eq "a native of each is as the Lisp of it" '() tr_unlike)
(assert-true "with a good part of them met, and a good part not" (every (# (< 100 %0 500)) tr_met))
(each (# (assert-error (cat "no answer for " (first %0)) (apply (second %0) (rest (rest %0))) {wrong_types}))
	(list (list "a line from two numbers" ray-box (doubles +double_0 +double_0) tr_x tr_lo tr_hi +double_1)
		(list "a box of whole numbers" ray-box tr_from tr_x (nums 0 0 0) tr_hi +double_1) (list "no end to the line" ray-box tr_from tr_x tr_lo tr_hi)
		(list "a ball of no size said" ray-ball tr_from tr_x tr_ball +double_1) (list "a radius of a whole number" ray-ball tr_from tr_x tr_ball 1 +double_1)
		(list "half a box" vec-dist-to-box tr_from tr_lo) (list "a place that is a list" vec-dist-to-box '(0 0 0) tr_lo tr_hi)))
