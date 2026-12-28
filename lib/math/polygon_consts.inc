;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the Lisp of the set operations of polygons and its natives both
; read, imported by ./polygon.inc, included by ./lisp.vp
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;two edges of a band this close at both ends, in the units a fixed number
;is held in, are the one edge: an edge of each set that lie along each
;other are worked out apart, and may not come to the very same number
(defq +poly_near 2)

;the edges are in one array of whole numbers, each an edge after another:
;its top and bottom y, its x at each, which way it goes, 1 down and -1 up,
;which set it is of, 0 or 1, its number, and, for the band it is in, its
;x at the top of the band and at the bottom, and what it is ordered by
(enums +poly_edge 0
	(enum yt yb xt xb wind set id x0 x1 key))

;what is asked of a band, in one number: the op in its low bits, then the
;winding rule of each set, and that the edges are to be ordered by their
;middle and not tried for crossing, and that the band before ended where
;this begins
(enums +poly_op 0
	(enum union intersect difference xor))
(defq +poly_op_mask (dec +poly_op_size))
(bits +poly (log2 +poly_op_size)
	(bit mode_a mode_b by_middle goes_on))
