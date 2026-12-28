(import "./struct.inc")

;lisp bindings
(ffi "gui/path/lisp_gen_arc" path-gen-arc)
; (path-gen-arc cx cy start end radius dst) -> dst
(ffi "gui/path/lisp_gen_cubic" path-gen-cubic)
; (path-gen-cubic p1x p1y p2x p2y p3x p3y p4x p4y dst) -> dst
(ffi "gui/path/lisp_gen_quadratic" path-gen-quadratic)
; (path-gen-quadratic p1x p1y p2x p2y p3x p3y dst) -> dst
(ffi "gui/path/lisp_filter" path-filter)
; (path-filter tol src dst) -> dst
(ffi "gui/path/lisp_simplify" path-simplify)
; (path-simplify tol src dst) -> dst
(ffi "gui/path/lisp_stroke_polygon" path-stroke-polygon)
; (path-stroke-polygon path radius join) -> paths
(ffi "gui/path/lisp_stroke_polyline" path-stroke-polyline)
; (path-stroke-polyline path radius join cap1 cap2) -> path
(ffi "gui/path/lisp_mat3x2_mul" mat3x2-mul)
; (mat3x2-mul ma mb [out]) -> out
(ffi "gui/path/lisp_mat3x4_mul" mat3x4-mul)
; (mat3x4-mul ma mb [out]) -> out
;the 3x4 matrix of a flat thing in space, twelve fixeds by rows, that does
;what mb does and then what ma does, lib/math/matrix.inc; out may be either
(ffi "gui/path/lisp_mat3x2_v2_mul" mat3x2-vec2-mul)
; (mat3x2-vec2-mul m3x2 src dst) -> dst
(ffi "gui/path/lisp_svg" path-svg)
; (path-svg d) -> commands

(defun path-smooth (src)
	; (path-smooth src) -> dst
	(cond
		((> (length src) 4)
			(defq out (path) src (partition src 2)
				last_point (first src) last_mid_point last_point
				mid_point last_mid_point)
			(each (# (setq last_mid_point mid_point
						mid_point (nums-add last_point (nums-scale (nums-sub %0 last_point) 0.5)))
					(path-gen-quadratic
						(first last_mid_point) (second last_mid_point)
						(first last_point) (second last_point)
						(first mid_point) (second mid_point)
						out)
					(setq last_point %0)) src)
			(push out (first last_point) (second last_point)))
		(src)))

(defun path-dash-to (cur x y)
	; (path-dash-to cur x y) -> cur
	;a point on the end of a dash, unless it is the one already there
	(defq n (length cur))
	(unless (and (>= n 2) (= (elem-get cur (- n 2)) x) (= (elem-get cur (dec n)) y))
		(push cur x y))
	cur)

(defun path-dash (src dash gap &optional closed)
	; (path-dash src dash gap [closed]) -> (path ...)
	;a line as dashes, each dash long with a gap after it, from its start,
	;each its own path to stroke. Closed, the line goes round back to its
	;start too. A dash that ends on a corner ends there, and none is of no
	;length
	(defq out (list) n (length src))
	(when (>= n 4)
		(defq x (first src) y (second src) cur (path x y) on :t left dash i 0
			end (if closed (+ n 2) n))
		(while (< (setq i (+ i 2)) end)
			(defq k (% i n) x1 (elem-get src k) y1 (elem-get src (inc k))
				dx (- x1 x) dy (- y1 y) len (sqrt (+ (* dx dx) (* dy dy))) at 0.0)
			(while (>= (- len at) left)
				(setq at (+ at left))
				(defq px (+ x (* dx (/ at len))) py (+ y (* dy (/ at len))))
				(cond
					(on (path-dash-to cur px py) (push out cur))
					(:t (setq cur (path px py))))
				(setq on (not on) left (if on dash gap)))
			(setq left (- left (- len at)) x x1 y y1)
			(if on (path-dash-to cur x1 y1)))
		(and on (>= (length cur) 4) (push out cur)))
	out)

(defun path-dashes (src pattern offset &optional closed)
	; (path-dashes src pattern offset [closed]) -> (path ...)
	;a line as dashes of a pattern, (dash gap dash gap ...), each dash its
	;own path to stroke, as (path-dash) has one dash and one gap. offset is
	;how far into the pattern the line starts, as SVG's stroke-dashoffset,
	;less than 0 from the end of it. Closed, the line goes round back to its
	;start too. A pattern of no length is the line as it is
	(defq out (list) n (length src) np (length pattern)
		plen (reduce (# (+ %0 (max 0.0 %1))) pattern 0.0))
	(cond
		((< n 4))
		((<= plen 0.0) (push out (if closed (cat src (slice src 0 2)) src)))
		(:t	;where in the pattern the line starts
			(defq o (% offset plen) k 0 on :t)
			(if (< o 0.0) (setq o (+ o plen)))
			(defq left (max 0.0 (first pattern)))
			(while (>= o left)
				(setq o (- o left) k (% (inc k) np) on (not on) left (max 0.0 (elem-get pattern k))))
			(setq left (- left o))
			(defq x (first src) y (second src) cur (path x y) i 0
				end (if closed (+ n 2) n))
			(while (< (setq i (+ i 2)) end)
				(defq j (% i n) x1 (elem-get src j) y1 (elem-get src (inc j))
					dx (- x1 x) dy (- y1 y) len (sqrt (+ (* dx dx) (* dy dy))) at 0.0)
				(while (and (> len 0.0) (>= (- len at) left))
					(setq at (+ at left))
					(defq px (+ x (* dx (/ at len))) py (+ y (* dy (/ at len))))
					(cond
						(on (path-dash-to cur px py) (if (>= (length cur) 4) (push out cur)))
						(:t (setq cur (path px py))))
					(setq k (% (inc k) np) on (not on) left (max 0.0 (elem-get pattern k))))
				(setq left (- left (- len at)) x x1 y y1)
				(if on (path-dash-to cur x1 y1)))
			(and on (>= (length cur) 4) (push out cur))))
	out)

(defun path-gen-ellipse (cx cy rx ry dst)
	; (path-gen-ellipse cx cy rx ry dst) -> dst
	(defq s 0.1 a (neg s))
	(while (< (++ a s) +fp_2pi)
		(push dst (+ cx (* rx (sin a))) (+ cy (* ry (cos a)))))
	dst)

(defun path-angle (x y)
	; (path-angle x y) -> angle
	;the angle of a vector, from the x axis round towards the y axis, in
	;radians, more than -pi and no more than pi. 0.0 for no vector at all.
	;A first guess good to a part in 300, then stepped twice toward where
	;the vector turned back by it lies along the x axis
	(defq len (sqrt (+ (* x x) (* y y))))
	(cond
		((= len 0.0) 0.0)
		(:t (setq x (/ x len) y (/ y len))
			(defq ax (abs x) ay (abs y)
				r (if (>= ax ay) (/ ay ax) (/ ax ay))
				a (+ (* (const (/ +fp_pi 4.0)) r) (* 0.273 r (- 1.0 r))))
			(if (< ax ay) (setq a (- +fp_hpi a)))
			(if (< x 0.0) (setq a (- +fp_pi a)))
			(if (< y 0.0) (setq a (neg a)))
			(times 2 (setq a (+ a (- (* (cos a) y) (* (sin a) x)))))
			a)))

(defun path-gen-earc (x1 y1 rx ry phi large sweep x2 y2 dst)
	; (path-gen-earc x1 y1 rx ry phi large sweep x2 y2 dst) -> dst
	;the arc of an ellipse from one point to another, as the A of an SVG
	;path has it: the two radii, the turn of the ellipse in radians, the
	;larger of the two arcs if large is not 0, drawn the way the angle
	;grows if sweep is not 0. The first point is taken to be in dst, the
	;rest are added, the last is the end point exactly. Radii too small
	;to reach are made as big as is needed, and with no radius, or no
	;distance to go, it is a line
	(setq rx (abs rx) ry (abs ry))
	;the half chord, turned to the ellipse, in units of its radii, is a
	;small number for a short arc of a big circle, and a fixed point
	;number holds a small one badly: the middle of the circle came out
	;pixels off, and a short arc jumped about as it was drawn. So it is
	;kept a thousand times bigger, ka kb and kl its length, and what is
	;wanted of it is its direction, ka and kb over kl, which is held well
	(defq cp (cos phi) sp (sin phi) k 1024.0
		hx (* 0.5 (- x1 x2)) hy (* 0.5 (- y1 y2))
		ka (if (= rx 0.0) 0.0 (/ (* (+ (* cp hx) (* sp hy)) k) rx))
		kb (if (= ry 0.0) 0.0 (/ (* (- (* cp hy) (* sp hx)) k) ry))
		m (max (abs ka) (abs kb))
		kl (if (= m 0.0) 0.0 (* m (sqrt (+ (* (/ ka m) (/ ka m)) (* (/ kb m) (/ kb m)))))))
	(cond
		;no radius, or no way to go at all: a line
		((or (= rx 0.0) (= ry 0.0) (= kl 0.0))
			(push dst x2 y2))
		(:t (when (> kl k)
				;too small to reach, so as small as will
				(defq lam (/ kl k))
				(setq rx (* rx lam) ry (* ry lam) ka (/ ka lam) kb (/ kb lam) kl k))
			(defq a (/ ka k) b (/ kb k) q (/ kl k)
				;how far the middle is from the chord, over half the chord,
				;by the direction of the chord: coef times a and times b
				far (sqrt (max 0.0 (- 1.0 (* q q))))
				far (if (eql (/= large 0.0) (/= sweep 0.0)) (neg far) far)
				ca (/ (* far ka) kl) cb (/ (* far kb) kl)
				;the centre, and the two ends as seen from it, on a unit circle
				ux (- a cb) uy (+ b ca)
				vx (- (neg a) cb) vy (+ (neg b) ca)
				cxp (* rx cb) cyp (neg (* ry ca))
				cx (+ (- (* cp cxp) (* sp cyp)) (* 0.5 (+ x1 x2)))
				cy (+ (+ (* sp cxp) (* cp cyp)) (* 0.5 (+ y1 y2)))
				t1 (path-angle ux uy)
				dt (path-angle (+ (* ux vx) (* uy vy)) (- (* ux vy) (* uy vx))))
			(cond
				((and (= sweep 0.0) (> dt 0.0)) (setq dt (- dt +fp_2pi)))
				((and (/= sweep 0.0) (< dt 0.0)) (setq dt (+ dt +fp_2pi))))
			;a chord is never more than an eighth of a pixel from the curve
			(defq n (max 2 (n2i (+ 1.0 (/ (abs dt) (sqrt (/ 1.0 (max 1.0 (max rx ry))))))))
				step (/ dt (n2q n)))
			(each! (lambda () (defq ang (+ t1 (* step (n2q (!)))) ex (* rx (cos ang)) ey (* ry (sin ang)))
					(push dst (+ cx (- (* cp ex) (* sp ey))) (+ cy (+ (* sp ex) (* cp ey))))) '() 1 n)
			(push dst x2 y2)))
	dst)

(defun path-gen-rect (x y x1 y1 rx ry dst)
	; (path-gen-rect x y x1 y1 rx ry dst) -> dst
	(cond
		((and rx ry (/= rx ry))
			;corners of an ellipse, from the top by the left
			(push dst (+ x rx) y)
			(path-gen-earc (+ x rx) y rx ry 0.0 0 0 x (+ y ry) dst)
			(push dst x (- y1 ry))
			(path-gen-earc x (- y1 ry) rx ry 0.0 0 0 (+ x rx) y1 dst)
			(push dst (- x1 rx) y1)
			(path-gen-earc (- x1 rx) y1 rx ry 0.0 0 0 x1 (- y1 ry) dst)
			(push dst x1 (+ y ry))
			(path-gen-earc x1 (+ y ry) rx ry 0.0 0 0 (- x1 rx) y dst))
		((and rx ry)
			(defq x (+ x rx) y (+ y ry) x1 (- x1 rx) y1 (- y1 ry))
			(path-gen-arc x y +fp_pi +fp_hpi rx dst)
			(path-gen-arc x y1 (const (+ +fp_pi +fp_hpi)) +fp_hpi rx dst)
			(path-gen-arc x1 y1 0.0 +fp_hpi rx dst)
			(path-gen-arc x1 y +fp_hpi +fp_hpi rx dst))
		((push dst x y x y1 x1 y1 x1 y))))

(defun path-gen-paths (d)
	; (path-gen-paths svg_d) -> ((:nil|:t path) ...)
	; :t closed, :nil open
	;drawn up to its first error, as SVG has it: (path-svg) gives the whole
	;sets of each command's numbers up to it; a path not begun by a move is
	;nothing
	(defq i 0 paths (list) d (path-svg (cat d " ")) p :nil
		cx 0.0 cy 0.0 cpx 0.0 cpy 0.0 last_cmd " ")
	(unless (find (first d) '("M" "m")) (setq d '("x")))
	(until (eql (defq cmd (elem-get d i)) "x")
		(++ i)
		;after a close, a new path from where it began
		(and (not p) (not (find cmd "MmZz"))
			(push paths (list :nil (setq p (path cpx cpy)))))
		(case cmd
			("M"
				(push paths (list :nil (setq p (path))))
				(while (num? (elem-get d i))
					(bind '(cpx cpy) (slice d i (++ i 2)))
					(push p cpx cpy)))
			("m"
				(push paths (list :nil (setq p (path))))
				(while (num? (elem-get d i))
					(bind '(x y) (slice d i (++ i 2)))
					(setq cpx (+ cpx x) cpy (+ cpy y))
					(push p cpx cpy)))
			("L"
				(while (num? (elem-get d i))
					(bind '(cpx cpy) (slice d i (++ i 2)))
					(push p cpx cpy)))
			("l"
				(while (num? (elem-get d i))
					(bind '(x y) (slice d i (++ i 2)))
					(setq cpx (+ cpx x) cpy (+ cpy y))
					(push p cpx cpy)))
			("H"
				(while (num? (elem-get d i))
					(bind '(cpx) (slice d i (++ i 1)))
					(push p cpx cpy)))
			("h"
				(while (num? (elem-get d i))
					(bind '(x) (slice d i (++ i)))
					(++ cpx x)
					(push p cpx cpy)))
			("V"
				(while (num? (elem-get d i))
					(bind '(cpy) (slice d i (++ i)))
					(push p cpx cpy)))
			("v"
				(while (num? (elem-get d i))
					(bind '(y) (slice d i (++ i)))
					(++ cpy y)
					(push p cpx cpy)))
			("C"
				(while (num? (elem-get d i))
					(bind '(x1 y1 x2 y2 x y) (slice d i (++ i 6)))
					(path-gen-cubic cpx cpy x1 y1 x2 y2 x y p)
					(setq cpx x cpy y cx x2 cy y2)))
			("c"
				(while (num? (elem-get d i))
					(bind '(x1 y1 x2 y2 x y) (slice d i (++ i 6)))
					(setq x1 (+ cpx x1) y1 (+ cpy y1)
						x2 (+ cpx x2) y2 (+ cpy y2)
						x (+ cpx x) y (+ cpy y))
					(path-gen-cubic cpx cpy x1 y1 x2 y2 x y p)
					(setq cpx x cpy y cx x2 cy y2)))
			("S"
				(while (num? (elem-get d i))
					(bind '(x2 y2 x y) (slice d i (++ i 4)))
					(if (find last_cmd "CScs")
						(defq x1 (- (* cpx 2.0) cx) y1 (- (* cpy 2.0) cy))
						(defq x1 cpx y1 cpy))
					(path-gen-cubic cpx cpy x1 y1 x2 y2 x y p)
					(setq cpx x cpy y cx x2 cy y2)))
			("s"
				(while (num? (elem-get d i))
					(bind '(x2 y2 x y) (slice d i (++ i 4)))
					(setq x2 (+ cpx x2) y2 (+ cpy y2)
						x (+ cpx x) y (+ cpy y))
					(if (find last_cmd "CScs")
						(defq x1 (- (* cpx 2.0) cx) y1 (- (* cpy 2.0) cy))
						(defq x1 cpx y1 cpy))
					(path-gen-cubic cpx cpy x1 y1 x2 y2 x y p)
					(setq cpx x cpy y cx x2 cy y2)))
			("Q"
				(while (num? (elem-get d i))
					(bind '(x1 y1 x y) (slice d i (++ i 4)))
					(path-gen-quadratic cpx cpy x1 y1 x y p)
					(setq cpx x cpy y cx x1 cy y1)))
			("q"
				(while (num? (elem-get d i))
					(bind '(x1 y1 x y) (slice d i (++ i 4)))
					(setq x1 (+ cpx x1) y1 (+ cpy y1)
						x (+ cpx x) y (+ cpy y))
					(path-gen-quadratic cpx cpy x1 y1 x y p)
					(setq cpx x cpy y cx x1 cy y1)))
			("T"
				(while (num? (elem-get d i))
					(bind '(x y) (slice d i (++ i 2)))
					(if (find last_cmd "QTqt")
						(defq x1 (- (* cpx 2.0) cx) y1 (- (* cpy 2.0) cy))
						(defq x1 cpx y1 cpy))
					(path-gen-quadratic cpx cpy x1 y1 x y p)
					(setq cpx x cpy y cx x1 cy y1)))
			("t"
				(while (num? (elem-get d i))
					(bind '(x y) (slice d i (++ i 2)))
					(setq x (+ cpx x) y (+ cpy y))
					(if (find last_cmd "QTqt")
						(defq x1 (- (* cpx 2.0) cx) y1 (- (* cpy 2.0) cy))
						(defq x1 cpx y1 cpy))
					(path-gen-quadratic cpx cpy x1 y1 x y p)
					(setq cpx x cpy y cx x1 cy y1)))
			("A"
				;an arc of an ellipse, its turn is in degrees
				(while (num? (elem-get d i))
					(bind '(rx ry x_axis_rotation large_arc_flag sweep_flag x y)
						(slice d i (++ i 7)))
					(path-gen-earc cpx cpy rx ry (* x_axis_rotation (const (/ +fp_pi 180.0)))
						large_arc_flag sweep_flag x y p)
					(setq cpx x cpy y)))
			("a"
				(while (num? (elem-get d i))
					(bind '(rx ry x_axis_rotation large_arc_flag sweep_flag x y)
						(slice d i (++ i 7)))
					(setq x (+ cpx x) y (+ cpy y))
					(path-gen-earc cpx cpy rx ry (* x_axis_rotation (const (/ +fp_pi 180.0)))
						large_arc_flag sweep_flag x y p)
					(setq cpx x cpy y)))
			(("Z" "z")
				(when p
					(bind '(cpx cpy) (slice p 0 2))
					(push p cpx cpy)
					(elem-set (last paths) 0 :t)
					(setq p :nil))))
		(setq last_cmd cmd))
	paths)

(defun path-stroke-polylines (dst radius joint cap1 cap2 src)
	; (path-stroke-polylines dst radius join cap1 cap2 src) -> dst
	(each (lambda (p)
			(push dst (path-stroke-polyline p radius joint cap1 cap2))) src)
	dst)

(defun path-stroke-polygons (dst radius joint src)
	; (path-stroke-polygons dst radius join src) -> dst
	(each (lambda (p)
			(bind '(p p1) (path-stroke-polygon p radius joint))
			(push dst p p1)) src)
	dst)

(defun path-glow (paths radii joint)
	; (path-glow paths radii join) -> (paths ...)
	;the halos round a shape, its closed paths stroked round each radius
	;with that join, +join_round for a soft one, one set of polygons for
	;each. A halo laps over
	;itself wherever the shape is thinner than it is wide, and where two
	;parts are close, so it is filled by the none zero rule: odd even would
	;leave holes there. Drawn the widest first, each in a colour that is
	;seen through, they glow
	(map (# (path-stroke-polygons (list) %0 joint paths)) radii))
