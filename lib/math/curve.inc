;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Closed curves in the plane: made of control points, sampled, and asked
; how they bend, where they cross themselves and where they come too near.
;
; A curve is two doubles, xs and zs, its samples in turn round the loop,
; the last joined to the first. Control points are made round a loop, a
; knot, a Lissajous figure crossing itself in a line across its middle,
; or a ring, twice round, crossing itself as often as it swells,
; (curve-controls); the closed centripetal Catmull-Rom spline through
; them, which neither loops nor cusps, (curve-dense); that taken at a
; whole number of samples round, each a step apart, (curve-resample).
; Where it turns tighter than a radius, as the spline does at the control
; point of a hairpin, it is eased, its turn spread along it, and taken
; again along the Catmull-Rom curve through its samples,
; (curve-round). Any of its values between its samples, (curve-mix), and
; the angle of two, (curve-angle). Its
; way along at each sample and how sharp it bends,
; (curve-ways); where it crosses itself, (curve-crosses), of a grid of its
; samples, (curve-grid), and whether parts far apart along it stay apart,
; (curve-clear?). And one curve that is not closed, nor of the plane, through
; keys of any many numbers each, (curve-through).
;
; lib/math/profile.inc gives a closed curve its heights. Drive's circuits
; are made of the two, apps/demos/drive/circuit.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vector.inc")

;module
(env-push)

;the least step of a centripetal knot
(defq +curve_knot_least (n2d 0.0001))

;;;;;;;;;;;;;;;;
; the control points and the spline through them
;;;;;;;;;;;;;;;;

(defun curve-controls (shape lobes n radius spread skew picks wander wide swell)
	; (curve-controls shape lobes n radius spread skew picks wander wide swell) -> ((x z) ...)
	;n control points, in turn round a :loop, or a :knot, a Lissajous
	;figure, x across wide times radius by its turn, z of lobes times the
	;turn, so many lobes up and down, one crossing fewer; skew moves the two
	;out of step, a quarter turn the most open. A knot's points are moved
	;the less near its middle, where it crosses, so it still does. Or a
	;:ring, twice round as far out as radius, swelling and shrinking swell
	;of it so many times, lobes, crossing itself as often; skew turns it,
	;its points moved half as much out and in. Each point's angle wanders
	;up to wander of the step between them, and how far out it is up to
	;spread of radius, by two picks each from 0 to 1
	(defq out (list) lobes (n2d lobes) turns (if (eql shape :ring) +double_2 +double_1))
	(times n
		(defq i (!) t (* turns +double_2pi (/ (+ (n2d i) (* (- (elem-get picks (* 2 i)) +double_1/2) wander)) (n2d n)))
			k (+ +double_1 (* spread (- (* +double_2 (elem-get picks (inc (* 2 i)))) +double_1))))
		(cond
			((eql shape :loop)
				(push out (list (* radius k (cos t)) (* radius k (sin t)))))
			((eql shape :ring)
				(defq r (* radius (+ +double_1 (* (- k +double_1) +double_1/2))
						(+ +double_1 (* swell (cos (* lobes t +double_1/2))))))
				(push out (list (* r (cos (+ t skew))) (* r (sin (+ t skew))))))
			(:t (defq x (* wide radius (sin (+ t skew))) z (* radius (sin (* lobes t)))
					w (min +double_1 (/ (abs x) radius)) k (+ +double_1 (* (- k +double_1) w)))
				(push out (list (* x k) (* z k))))))
	out)

(defun curve-knot (a b)
	; (curve-knot a b) -> double
	;the step of a centripetal knot, the root of the distance
	(bind '(ax az) a)
	(bind '(bx bz) b)
	(defq dx (- bx ax) dz (- bz az))
	(max +curve_knot_least (sqrt (sqrt (+ (* dx dx) (* dz dz))))))

(defun curve-lerp (a b ta tb t)
	; (curve-lerp a b ta tb t) -> (x z)
	;a point between two at knots ta tb, at knot t
	(bind '(ax az) a)
	(bind '(bx bz) b)
	(defq u (/ (- t ta) (- tb ta)) v (- +double_1 u))
	(list (+ (* v ax) (* u bx)) (+ (* v az) (* u bz))))

(defun curve-dense (controls fine fine_most)
	; (curve-dense controls fine fine_most) -> (xs zs)
	;the closed spline through the control points, fine points of each
	;segment at least, none more than fine_most apart along it, centripetal
	;so it neither loops nor cusps
	(defq n (length controls) xs (doubles) zs (doubles) least fine)
	(times n
		(defq i (!) p0 (elem-get controls (% (+ i n -1) n)) p1 (elem-get controls i)
			p2 (elem-get controls (% (inc i) n)) p3 (elem-get controls (% (+ i 2) n))
			t0 +double_0 t1 (+ t0 (curve-knot p0 p1)) t2 (+ t1 (curve-knot p1 p2)) t3 (+ t2 (curve-knot p2 p3))
			fine (max least (inc (n2i (/ (* (- t2 t1) (- t2 t1)) fine_most)))))
		(times fine
			(defq t (+ t1 (* (- t2 t1) (/ (n2d (!)) (n2d fine))))
				a1 (curve-lerp p0 p1 t0 t1 t) a2 (curve-lerp p1 p2 t1 t2 t) a3 (curve-lerp p2 p3 t2 t3 t)
				b1 (curve-lerp a1 a2 t0 t2 t) b2 (curve-lerp a2 a3 t1 t3 t))
			(bind '(x z) (curve-lerp b1 b2 t1 t2 t))
			(push xs x)
			(push zs z)))
	(list xs zs))

(defun curve-through (keys sub)
	; (curve-through (key ...) sub) -> (doubles ...)
	;the keys, lists of as many numbers, and sub steps from each to the next,
	;on the Catmull-Rom curve through them all, not closed, its keys evenly
	;apart: the cross sections of a hull, a camera's path
	(defq keys (map (# (apply (const doubles) (map (const n2d) %0))) keys) n (length keys) out (list))
	(times (dec n)
		(defq i (!) a (elem-get keys (max 0 (dec i))) b (elem-get keys i) c (elem-get keys (inc i)) d (elem-get keys (min (dec n) (+ i 2)))
			;what t, its square and its cube are times
			k1 (nums-sub c a)
			k2 (nums-add (nums-sub (nums-scale a +double_2) (nums-scale b +double_5)) (nums-sub (nums-scale c +double_4) d))
			k3 (nums-add (nums-sub (nums-scale b +double_3) a) (nums-sub d (nums-scale c +double_3)))
			k0 (nums-scale b +double_2))
		(times sub
			(defq t (/ (n2d (!)) (n2d sub)) t2 (* t t))
			(push out (nums-scale (nums-add k0 (nums-add (nums-scale k1 t) (nums-add (nums-scale k2 t2) (nums-scale k3 (* t2 t))))) +double_1/2))))
	(push out (last keys)))

;;;;;;;;;;;;;;;;
; samples
;;;;;;;;;;;;;;;;

(ffi (path-to-absolute "./curve_mix") curve-mix)
; (curve-mix vs at) -> double
;a closed curve's value so far round, at, a number of its samples, any
;real, wrapped round: the Catmull-Rom curve through its samples vs, a
;doubles, of the four about it, native, lib/math/lisp.vp

(ffi (path-to-absolute "./curve_mixes") curve-mixes)
; (curve-mixes curves at out) -> out
;each of a list of closed curves, all of as many samples, so far round,
;at: its value to out, a doubles of as many, each as (curve-mix) gives
;it, the place and the weights worked the once for them all
(ffi (path-to-absolute "./curve_angle") curve-angle)
; (curve-angle xs zs at) -> double
;the angle of the point of two closed curves of as many samples so far
;round, at, (atan2 z x) of their values, (curve-mix): a curve's way, of
;the samples of its way, native, lib/math/lisp.vp

(ffi (path-to-absolute "./curve_hermite") curve-hermite)
; (curve-hermite a0 m0 a1 m1 len d) -> (at way)
;a cubic Hermite curve from a0 going m0 a unit along to a1 going m1, len
;along: where it is d along it and how fast it goes there, native,
;lib/math/lisp.vp

(defun curve-lengths (xs zs)
	; (curve-lengths xs zs) -> (lens total)
	;how far along the closed line each point is, and the last back to the
	;first, and how far round it is
	(defq n (length xs) lens (doubles +double_0) total +double_0)
	(times n
		(defq i (!) j (% (inc i) n) dx (- (elem-get xs j) (elem-get xs i)) dz (- (elem-get zs j) (elem-get zs i)))
		(setq total (+ total (sqrt (+ (* dx dx) (* dz dz)))))
		(push lens total))
	(list lens total))

(defun curve-resample (xs zs step_most)
	; (curve-resample xs zs step_most) -> (xs zs step)
	;the closed line at a whole number of samples round, each step apart,
	;no more than most, along the straights between its points
	(bind '(lens total) (curve-lengths xs zs))
	(defq n (length xs) m (n2i (/ total step_most)) step (/ total (n2d m)) oxs (doubles) ozs (doubles) at 0)
	(times m
		(defq s (* step (n2d (!))))
		(while (> s (elem-get lens (inc at))) (setq at (inc at)))
		(defq j (% (inc at) n) l0 (elem-get lens at) u (/ (- s l0) (- (elem-get lens (inc at)) l0)))
		(push oxs (+ (elem-get xs at) (* u (- (elem-get xs j) (elem-get xs at)))))
		(push ozs (+ (elem-get zs at) (* u (- (elem-get zs j) (elem-get zs at))))))
	(list oxs ozs step))

(defun curve-resample-spline (xs zs step_most)
	; (curve-resample-spline xs zs step_most) -> (xs zs step)
	;the closed line of samples near a step apart sampled again a whole
	;number of them round, each step apart, no more than most, along the
	;Catmull-Rom curve through them, not the straight between, so no bend
	;is made a polygon
	(bind '(lens total) (curve-lengths xs zs))
	(defq n (length xs) m (n2i (/ total step_most)) step (/ total (n2d m)) oxs (doubles) ozs (doubles) at 0
		mix (lambda (vs f)
			(defq p0 (elem-get vs (% (+ at n -1) n)) p1 (elem-get vs at)
				p2 (elem-get vs (% (inc at) n)) p3 (elem-get vs (% (+ at 2) n)) f2 (* f f) f3 (* f2 f))
			(+ (* p1 (+ (- (* +double_2 f3) (* +double_3 f2)) +double_1)) (* p2 (- (* +double_3 f2) (* +double_2 f3)))
				(* (- p2 p0) +double_1/2 (+ (- f3 (* +double_2 f2)) f)) (* (- p3 p1) +double_1/2 (- f3 f2)))))
	(times m
		(defq s (* step (n2d (!))))
		(while (and (< at (dec n)) (> s (elem-get lens (inc at)))) (setq at (inc at)))
		(defq l0 (elem-get lens at) f (/ (- s l0) (- (elem-get lens (inc at)) l0)))
		(push oxs (mix xs f))
		(push ozs (mix zs f)))
	(list oxs ozs step))

;;;;;;;;;;;;;;;;
; how it bends
;;;;;;;;;;;;;;;;

(defun curve-turn (xs zs i)
	; (curve-turn xs zs i) -> double
	;how sharp the closed line turns at sample i, 1 over its radius, plus
	;to the left: the turn from the step before to the step after, over
	;half their length
	(defq n (length xs) i (num-wrap i n) a (% (+ i n -1) n) b (% (inc i) n)
		ax (- (elem-get xs i) (elem-get xs a)) az (- (elem-get zs i) (elem-get zs a))
		bx (- (elem-get xs b) (elem-get xs i)) bz (- (elem-get zs b) (elem-get zs i)))
	(/ (atan2 (- (* ax bz) (* az bx)) (+ (* ax bx) (* az bz)))
		(* +double_1/2 (+ (sqrt (+ (* ax ax) (* az az))) (sqrt (+ (* bx bx) (* bz bz)))))))

(defun curve-round (xs zs step step_most least span look passes)
	; (curve-round xs zs step step_most least span look passes) -> (xs zs step)
	;the closed line of samples step apart with none turning tighter than
	;least round: the stretch round each run of those that do, span either
	;side, or less on a line too short to hold it, eased a pass at a time, each of its samples moved toward the
	;middle of its two by a share that grows from none at the stretch's
	;ends to half at its middle, so the turn spreads along it as a smooth
	;swell with no edge, till none turns too tight, looked at every look
	;passes, or passes; then sampled again along the curve through it, no
	;more than most apart, (curve-resample-spline). A line with none as it
	;was, xs and zs eased in place
	(defq n (length xs) tight (/ +double_1 least) runs (list))
	(times n
		(when (> (abs (curve-turn xs zs (!))) tight)
			(if (and (nempty? runs) (<= (- (!) (second (last runs))) (* 2 span)))
				(elem-set (last runs) 1 (!))
				(push runs (list (!) (!))))))
	(cond
		((empty? runs) (list xs zs step))
		(:t (each (lambda ((i0 i1))
					;a stretch never round the loop onto itself
					(defq reach (max 1 (min span (dec (/ (- n (- i1 i0)) 2))))
						lo (- i0 reach) len (+ (- i1 i0) (* 2 reach)) pass 0 shares (doubles)
						rx (doubles) rz (doubles)
						back (lambda ()
							(each! (lambda (x z)
									(defq i (num-wrap (+ lo (!)) n))
									(elem-set xs i x)
									(elem-set zs i z))
								(list rx rz) 1 len)))
					(times (inc len)
						(defq i (num-wrap (+ lo (!)) n))
						(push rx (elem-get xs i))
						(push rz (elem-get zs i))
						(push shares (* +double_1/2 (defq u (sin (/ (* +double_pi (n2d (!))) (n2d len)))) u)))
					(defq inner (slice shares 1 len)
						ease (lambda (r)
							(defq at (slice r 1 len))
							(cat (slice r 0 1)
								(nums-add at (nums-mul inner (nums-sub (nums-scale (nums-add (slice r 0 (dec len)) (slice r 2 (inc len))) +double_1/2) at)))
								(slice r len (inc len)))))
					(while (and (< pass passes)
							(or (/= (% pass look) 0)
								(progn (back) (some! (lambda () (> (abs (curve-turn xs zs (!))) tight)) '() :nil (inc lo) (+ lo len)))))
						(setq pass (inc pass) rx (ease rx) rz (ease rz))
						(if (= (% pass 64) 0) (task-slice)))
					(back))
				runs)
			(curve-resample-spline xs zs step_most))))

(defun curve-ways (xs zs step smooth)
	; (curve-ways xs zs step smooth) -> (txs tzs ks)
	;the way along at each sample, of length 1, and how sharp it bends, 1
	;over its radius, plus to the left, smoothed over smooth samples either
	;way
	(defq n (length xs) txs (doubles) tzs (doubles) raw (doubles) ks (doubles))
	(times n
		(defq i (!) a (% (+ i n -1) n) b (% (inc i) n)
			dx (- (elem-get xs b) (elem-get xs a)) dz (- (elem-get zs b) (elem-get zs a))
			l (sqrt (+ (* dx dx) (* dz dz))))
		(push txs (/ dx l))
		(push tzs (/ dz l)))
	(times n
		(defq i (!) a (% (+ i n -1) n) b (% (inc i) n))
		;the turn from the way before to the way after, over two steps
		(push raw (/ (- (* (elem-get txs a) (elem-get tzs b)) (* (elem-get tzs a) (elem-get txs b)))
			(* +double_2 step))))
	(defq w smooth span (n2d (inc (* 2 w))))
	(times n
		(defq i (!) sum +double_0)
		(each! (lambda () (setq sum (+ sum (elem-get raw (% (+ i n (!)) n))))) '() (neg w) (inc w))
		(push ks (/ sum span)))
	(list txs tzs ks))

(defun curve-smooth? (xs zs kink)
	; (curve-smooth? xs zs kink) -> :t | :nil
	;no step turns more than kink, a cos, from the one before: past it the
	;line doubles back on itself, which a smoothed sharpness misses
	(defq n (length xs) i -1 good :t)
	(while (and good (< (setq i (inc i)) n))
		(defq a (% (+ i n -1) n) b (% (inc i) n)
			ax (- (elem-get xs i) (elem-get xs a)) az (- (elem-get zs i) (elem-get zs a))
			bx (- (elem-get xs b) (elem-get xs i)) bz (- (elem-get zs b) (elem-get zs i)))
		(if (< (+ (* ax bx) (* az bz)) (* kink (sqrt (* (+ (* ax ax) (* az az)) (+ (* bx bx) (* bz bz))))))
			(setq good :nil))
		(if (= (logand i 255) 0) (task-slice)))
	good)

;;;;;;;;;;;;;;;;
; where it crosses, and where it comes too near
;;;;;;;;;;;;;;;;

(defun curve-apart (i j n)
	; (curve-apart i j n) -> num
	;how many samples apart two are, round the loop
	(defq d (abs (- i j)))
	(min d (- n d)))

(defun curve-grid (xs zs cell)
	; (curve-grid xs zs cell) -> Fmap
	;the samples in each cell of a grid of that size, by "cx cz"
	(defq grid (Fmap 101))
	(times (length xs)
		(defq key (cat (str (n2i (floor (/ (elem-get xs (!)) cell)))) " " (str (n2i (floor (/ (elem-get zs (!)) cell))))))
		(. grid :update key (# (push (ifn %0 (list)) (!)))))
	grid)

(defun curve-near (grid cell x z)
	; (curve-near grid cell x z) -> (i ...)
	;the samples of the cells round a place
	(defq cx (n2i (floor (/ x cell))) cz (n2i (floor (/ z cell))) out (list))
	(each! (lambda ()
			(defq dx (!))
			(each! (lambda ()
					(if (defq is (. grid :find (cat (str (+ cx dx)) " " (str (+ cz (!))))))
						(setq out (cat out is))))
				'() -1 2))
		'() -1 2)
	out)

(defun curve-sine (txs tzs i j)
	; (curve-sine txs tzs i j) -> double
	;the sine of the angle two samples cross at, of their ways along
	(abs (- (* (elem-get txs i) (elem-get tzs j)) (* (elem-get tzs i) (elem-get txs j)))))

(defun curve-crosses (xs zs grid cell far)
	; (curve-crosses xs zs grid cell far) -> ((i j) ...)
	;where the line crosses itself, each pair of segments that cross, i
	;the less, of parts at least far samples apart, (curve-grid)
	(defq n (length xs) out (list))
	(times n
		;the node's other tasks a turn, the music's player may be one
		(if (= (logand (!) 63) 0) (task-slice))
		(defq i (!) i1 (% (inc i) n) ax (elem-get xs i) az (elem-get zs i)
			bx (elem-get xs i1) bz (elem-get zs i1))
		(each (lambda (j)
				(when (and (> j i) (> (curve-apart i j n) far))
					(defq j1 (% (inc j) n) cx (elem-get xs j) cz (elem-get zs j)
						dx (elem-get xs j1) dz (elem-get zs j1)
						rx (- bx ax) rz (- bz az) sx (- dx cx) sz (- dz cz)
						den (- (* rx sz) (* rz sx)))
					(when (/= den +double_0)
						(defq qx (- cx ax) qz (- cz az)
							u (/ (- (* qx sz) (* qz sx)) den) v (/ (- (* qx rz) (* qz rx)) den))
						(and (>= u +double_0) (< u +double_1) (>= v +double_0) (< v +double_1)
							(notany (lambda ((a b)) (and (< (curve-apart a i n) far) (< (curve-apart b j n) far))) out)
							(push out (list i j))))))
			(curve-near grid cell ax az)))
	out)

(defun curve-clear? (xs zs grid cell gap far crosses near)
	; (curve-clear? xs zs grid cell gap far crosses near) -> :t | :nil
	;do no two parts of the line far apart along it come nearer than gap,
	;but within near samples of where it crosses, (curve-grid)
	(defq n (length xs) gap2 (* gap gap) ok :t)
	(times n
		(if (= (logand (!) 63) 0) (task-slice))
		(when ok
			(defq i (!) x (elem-get xs i) z (elem-get zs i))
			(unless (some (lambda ((a b)) (or (< (curve-apart a i n) near) (< (curve-apart b i n) near))) crosses)
				(each (lambda (j)
						(when (> (curve-apart i j n) far)
							(defq dx (- (elem-get xs j) x) dz (- (elem-get zs j) z))
							(if (< (+ (* dx dx) (* dz dz)) gap2) (setq ok :nil))))
					(curve-near grid cell x z)))))
	ok)

;module
(export-symbols '(curve-mix curve-mixes curve-angle curve-hermite curve-controls curve-dense curve-through curve-resample curve-resample-spline curve-turn curve-round
	curve-ways curve-smooth? curve-apart curve-grid curve-near curve-sine curve-crosses curve-clear?))
(env-pop)
