;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; set logic of polygons
;
; Two sets of polygons, each a list of paths as (:fpoly) fills them, and
; what is in both, in either, in the first and not the second, or in just
; one: (poly-op). What comes back is a list of paths, to fill by either
; winding rule, a hole goes round the other way to what it is a hole in.
;
; A path is fixed point, 48.16, and so is all of this. The fixed numbers
; are taken as the whole numbers they are held as, and every sum is of
; whole numbers: nothing is rounded but where a point has to be made
; that was not there, where two edges cross, and that is made once.
;
; How. It is the scan line of a fill, with bands for lines:
;
; * every y a point is at cuts the plane into bands, and within a band
;   every y at which two edges cross cuts it again. So in a band no two
;   edges cross, and each edge that is in it goes from its top to its
;   bottom.
; * in a band the edges are put in order across, and gone along with a
;   count of how many times each set is wound round. Where what is asked
;   for begins to be so and where it ends are an edge each, and between
;   them is a piece of the answer, with four corners.
; * the left of a piece is a line going down and the right a line going
;   up. Along the line between two bands, where one has a piece and the
;   other has none there is a line across. Each line begins where
;   another ends, they are joined up into rings, and those are the answer.
; * lines that follow one another along the one edge are one line, so
;   a ring has a point only where the edge it follows changes.
;
; The work of a band is native code, lib/math/lisp.vp: (poly-band),
; (poly-cuts), (poly-lines), (poly-rings), (poly-scan), (poly-setup) and
; (poly-hit). Each but (poly-setup) is held by its test to the Lisp it
; was written from, tests/lib/math/polygon_ref.inc. All else is Lisp. No
; function here calls itself.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vector.inc")
(import "./polygon_consts.inc")

(defun poly-raw (paths)
	; (poly-raw paths) -> ((x y ...) ...)
	;the paths with each number as the whole number it is held as
	(map (lambda (p) (map (# (n2i (* %0 65536.0))) p)) paths))

(defun poly-num (raw)
	; (poly-num raw) -> fixed
	;the fixed number that is held as this whole number, its whole part
	;and its fraction made apart, so a big one has the room
	(+ (n2q (>>> raw 16)) (/ (n2q (logand raw 0xffff)) 65536.0)))

(defun poly-fixed (raw)
	; (poly-fixed ((x y ...) ...)) -> paths
	(map (lambda (p) (apply (const path) (map (const poly-num) p))) raw))

;the native one, lib/math/lisp.vp
(ffi (path-to-absolute "./poly_band") poly-band)
; (poly-band edges active y0 y1 mode out) -> :nil | out

;the native one
(ffi (path-to-absolute "./poly_cuts") poly-cuts)
; (poly-cuts edges active ya yb cuts) -> cuts

;the native one
(ffi (path-to-absolute "./poly_lines") poly-lines)
; (poly-lines out y0 y1 above below segs openl openr) -> below

(ffi (path-to-absolute "./poly_rings") poly-rings)
; (poly-rings segs) -> paths

(ffi (path-to-absolute "./poly_scan") poly-scan)
; (poly-scan edges ys openl openr mode segs) -> segs

(ffi (path-to-absolute "./poly_setup") poly-setup)
; (poly-setup a b edges ys openl openr) -> edges

(defun poly-segs (op a b &optional mode_a mode_b)
	; (poly-segs op a b [mode_a mode_b]) -> segs
	;the lines of what (poly-op) gives, 5 numbers each, not yet joined
	;into rings: where one starts and ends, and the edge it is of
	;op is :union, :intersect, :difference, a and not b, or :xor.
	;a and b are lists of paths, either may be empty. A mode is the
	;winding rule a set is filled by, as (:fpoly) has them, 0 odd even,
	;the default, or 1 non zero
	(setd mode_a 0 mode_b 0)
	(defq ys (nums) edges (nums) openl (nums) openr (nums)
		mode (+ (case op (:union +poly_op_union) (:intersect +poly_op_intersect)
				(:difference +poly_op_difference) (:t +poly_op_xor))
			(if (= mode_a 0) 0 +poly_mode_a) (if (= mode_b 0) 0 +poly_mode_b)))
	;the edges, the highest first, each with its place for a number
	(poly-setup a b edges ys openl openr)
	(poly-scan edges ys openl openr mode (nums)))

(defun poly-op (op a b &optional mode_a mode_b)
	; (poly-op op a b [mode_a mode_b]) -> paths
	;op is :union, :intersect, :difference, a and not b, or :xor.
	;a and b are lists of paths, either may be empty. A mode is the
	;winding rule a set is filled by, as (:fpoly) has them, 0 odd even,
	;the default, or 1 non zero
	(poly-rings (poly-segs op a b mode_a mode_b)))

(defun poly-union (a b &optional mode_a mode_b) (poly-op :union a b mode_a mode_b))
(defun poly-intersect (a b &optional mode_a mode_b) (poly-op :intersect a b mode_a mode_b))
(defun poly-difference (a b &optional mode_a mode_b) (poly-op :difference a b mode_a mode_b))
(defun poly-xor (a b &optional mode_a mode_b) (poly-op :xor a b mode_a mode_b))

(defun poly-area (paths)
	; (poly-area paths) -> fixed
	;the area of a list of paths, one that goes round the other way taken
	;off, so what (poly-op) gives has the area that is filled. Not less
	;than 0. Each path is summed about its first point, and the sum kept
	;in two parts, so nothing is lost and nothing runs out of room
	(defq high 0 low 0)
	(each (lambda (p)
			(defq n (length p))
			(when (>= n 6)
				(defq ox (first p) oy (second p) x0 (- (elem-get p (- n 2)) ox) y0 (- (elem-get p (- n 1)) oy) i 0)
				(while (< i n)
					(defq x1 (- (elem-get p i) ox) y1 (- (elem-get p (inc i)) oy)
						cross (- (* x0 y1) (* x1 y0)))
					(setq high (+ high (>>> cross 16)) low (+ low (logand cross 0xffff))
						x0 x1 y0 y1 i (+ i 2)))))
		(poly-raw paths))
	(poly-num (abs (>>> (+ high (>>> low 16)) 1))))

(defun poly-hull (paths)
	; (poly-hull paths) -> path
	;the least path with no dent in it that has every point of the paths
	;in it or on it. Its points go round the one way, whatever the paths
	;do. Points that are all in one line give the two ends of it
	(defq keys (list))
	(each (lambda (p)
			(defq i 0 n (length p))
			(while (< i n)
				;a point as one number, to sort by x and then y
				(push keys (+ (<< (elem-get p i) 32) (+ (elem-get p (inc i)) 0x80000000)))
				(setq i (+ i 2))))
		(poly-raw paths))
	(setq keys (usort keys (const -)))
	(defq xs (map (# (>>> %0 32)) keys) ys (map (# (- (logand %0 0xffffffff) 0x80000000)) keys)
		n (length keys) hx (list) hy (list) i 0 base 1 pass 0)
	(cond
		((< n 3))
		(:t ;along the bottom from the left, then back along the top
			(while (< pass 2)
				(while (if (= pass 0) (< i n) (>= i 0))
					(defq x (elem-get xs i) y (elem-get ys i) more :t)
					(while (and more (> (length hx) base))
						(defq ax (last hx) ay (last hy) bx (elem-get hx -3) by (elem-get hy -3))
						(if (<= (- (* (- ax bx) (- y by)) (* (- ay by) (- x bx))) 0)
							(progn (pop hx) (pop hy))
							(setq more :nil)))
					(push hx x) (push hy y)
					(setq i (if (= pass 0) (inc i) (dec i))))
				(setq pass (inc pass) base (length hx) i (- n 2)))
			;the last is the first again
			(pop hx) (pop hy)
			(setq xs hx ys hy)))
	(defq out (list))
	(each (# (push out %0 %1)) xs ys)
	(first (poly-fixed (list out))))

(ffi (path-to-absolute "./poly_hit") poly-hit)
; (poly-hit a b mode_a mode_b) -> :t | :nil

(defun poly-hit? (a b &optional mode_a mode_b)
	; (poly-hit? a b [mode_a mode_b]) -> :t | :nil
	;do two sets of polygons touch, as (poly-hit-ref?) above tells it, in
	;native code. Not a hull is made for it: an edge of the one that has
	;no part in the box of the other is passed over, and that is enough
	(poly-hit a b (ifn mode_a 0) (ifn mode_b 0)))

(defun poly-sweep (shape points)
	; (poly-sweep shape points) -> paths
	;what a shape covers as it is moved along a line. shape is a path
	;about 0 0 with no dent in it, points the line it goes along, x y
	;x y. At each point is the shape, each two that follow one another
	;are joined by the hull of them both, and all of the hulls are made
	;one
	(defq hulls (list) n (length points) i 0 last_at :nil)
	(while (< i n)
		(defq x (elem-get points i) y (elem-get points (inc i)) at (path) j 0)
		(while (< j (length shape))
			(push at (+ x (elem-get shape j)) (+ y (elem-get shape (inc j))))
			(setq j (+ j 2)))
		(if last_at (push hulls (poly-hull (list last_at at))))
		(setq last_at at i (+ i 2)))
	(cond
		((empty? hulls) (if last_at (list (poly-hull (list last_at))) (list)))
		(:t (poly-union hulls (list) 1))))
