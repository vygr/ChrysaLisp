;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A path's frame: a line of samples, and at each where it is and its ways,
; for what is built along it to be fitted to it.
;
; At each sample of a path its origin, the way across it, d, the way
; under it, drop, the way along it and the up its faces are lit by, and a
; bank, lifting a place across as far as half across, level past it, and
; how far along the path it is. A place on it is so far across and so far
; under, (path-at), on the bank, or level, (path-level). A road is a path
; of a closed curve with heights and banks, lib/math/curve.inc, across
; level to the left, under straight down, (path-make); any other line is
; one of its frames as they are, (path-frames), the arch of a tunnel's
; mouth say, across out of its face and under in to the bore.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")

;a path's frame, (path-frames)
(enums +spine 0
	(enum origins acrosses unders ways ups banks half alongs n loop))

;module
(env-push)

(defun path-frames (origins acrosses unders ways ups banks half alongs &optional loop)
	; (path-frames origins acrosses unders ways ups banks half alongs [loop]) -> spine
	;a path of the frames given, each a list of doubles of three, one a
	;sample: its origin, its way across and under, of length 1, its way
	;along and its up, of length 1; banks a doubles, the rise of a metre
	;across up to half across; alongs a doubles, how far along each is; loop
	;how far round it is if it is a loop, so a sample past its end is that
	;much further along, else none
	(list origins acrosses unders ways ups banks half alongs (length origins) (ifn loop +double_0)))

(defun path-make (xs zs hs txs tzs banks step half)
	; (path-make xs zs hs txs tzs banks step half) -> spine
	;a road's path of n samples step apart round a loop, its middle xs zs,
	;its heights hs, its ways along txs tzs, of length 1, level, its banks,
	;the rise of a metre across to the left, up to half across: across
	;level to the left, under straight down, lit by the up of its bank and
	;grade
	(defq n (length xs) origins (list) acrosses (list) unders (list) ways (list) ups (list) alongs (doubles))
	(times n
		(defq i (!) tx (elem-get txs i) tz (elem-get tzs i) bank (elem-get banks i)
			grade (/ (- (elem-get hs (% (inc i) n)) (elem-get hs (% (+ i n -1) n))) (* +double_2 step)))
		(push origins (doubles (elem-get xs i) (elem-get hs i) (elem-get zs i)))
		(push acrosses (doubles (neg tz) +double_0 tx))
		(push unders (const (doubles +double_0 +double_-1 +double_0)))
		(push ways (doubles tx +double_0 tz))
		(push ups (vec-norm (doubles (+ (* bank tz) (neg (* grade tx))) +double_1 (- (neg (* bank tx)) (* grade tz)))))
		(push alongs (* (n2d i) step)))
	(path-frames origins acrosses unders ways ups banks half alongs (* (n2d n) step)))

(defun path-n (spine)
	; (path-n spine) -> num
	(elem-get spine +spine_n))

(defun path-index (spine i)
	; (path-index spine i) -> num
	;sample i of the path, round its loop
	(defq n (path-n spine))
	(num-wrap i n))

(defun path-lift (spine i d)
	; (path-lift spine i d) -> double
	;how far the bank at sample i lifts a place d across, as far as half
	;across and level past that, (path-at)
	(defq half (elem-get spine +spine_half))
	(* (elem-get (elem-get spine +spine_banks) (path-index spine i)) (max (neg half) (min half d))))

(defun path-level (spine i d rise)
	; (path-level spine i d rise) -> (p up)
	;the place at sample i, d across, rise over its origin against its way
	;under, not banked, and its up
	(defq k (path-index spine i) o (elem-get (elem-get spine +spine_origins) k))
	(list (nums-add o (nums-add (nums-scale (elem-get (elem-get spine +spine_acrosses) k) d) (nums-scale (elem-get (elem-get spine +spine_unders) k) (neg rise))))
		(elem-get (elem-get spine +spine_ups) k)))

(defun path-at (spine i d drop)
	; (path-at spine i d drop) -> (p up)
	;the place at sample i, d across, drop under it, on its bank as far as
	;half across and level past that, and its up
	(path-level spine i d (- (path-lift spine i d) drop)))

(defun path-way (spine i)
	; (path-way spine i) -> doubles
	;the way along at sample i, of length 1
	(elem-get (elem-get spine +spine_ways) (path-index spine i)))

(defun path-out (spine i side)
	; (path-out spine i side) -> doubles
	;the way across at sample i, side 1, or back, -1, of length 1
	(nums-scale (elem-get (elem-get spine +spine_acrosses) (path-index spine i)) (n2d side)))

(defun path-along (spine i t)
	; (path-along spine i t) -> double
	;how far along the path sample i is, and t of the way on to the next,
	;each lap of a loop round it further
	(defq alongs (elem-get spine +spine_alongs) n (path-n spine)
		at (lambda (i) (defq k (path-index spine i)) (+ (elem-get alongs k) (* (n2d (/ (- i k) n)) (elem-get spine +spine_loop))))
		a (at i))
	(if (= t +double_0) a (+ a (* t (- (at (inc i)) a)))))

(defun path-between (a b t)
	; (path-between a b t) -> (p up)
	;the place t of the way from place a to place b, each (p up), the up of
	;the nearer
	(list (vec-lerp (first a) (first b) t)
		(second (if (< t +double_1/2) a b))))

;module
(export-symbols '(path-frames path-make path-n path-index path-at path-lift path-level path-way path-out path-along path-between))
(env-pop)
