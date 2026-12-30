;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Boxes in boxes, so what is near a place, or on a line, is found with
; no look at all the rest: ./names.inc says how one is laid out.
;
; Which box is in which goes by how many there are and no more, so as
; things move it is only fitted to them again, (nest-fit), and what order
; they are in, (nest-order), that near ones are next to each other, may
; be worked out now and then: an old one is as right, and slower.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "./names.inc")

(ffi (path-to-absolute "./nest_fit") nest-fit)
; (nest-fit rows boxes) -> rows
;each box of a nest made the least that has all in it, by where the things
;are now, a floats of +nest_box of each. In VP, ./lisp.vp

(ffi (path-to-absolute "./nest_boxes") nest-boxes)
; (nest-boxes things shapes more boxes) -> boxes
;the box round each of some things, (nest-thing) of each one after another in
;a doubles, by the box round its shape, (nest-shape), as it is turned and as
;big as it is made, and more, a double, all round: to boxes, a floats of
;+nest_box of each. In VP

(ffi (path-to-absolute "./nest_met") nest-met)
; (nest-met rows row from way far) -> :nil | row
;the first row from one on that is a thing's and its box met by a line from
;a place, no more than far along a way. Gone on from the row after it, with
;a far that is less once so much is known, it is all the line may meet. In VP

(ffi (path-to-absolute "./nest_touch") nest-touch)
; (nest-touch rows row low high) -> :nil | row
;the first row from one on that is a thing's and its box touched by the one
;from low to high. In VP

;module
(env-push)

;how much further out, of how far off it is, a side is said to be as a single
(defq +nest_out (/ +double_1 (n2d (<< 1 23))))

(defun nest-first (n)
	; (nest-first num) -> num
	;of so many things in a box, 2 or more, how many are in the first of
	;the two in it: the most that is a power of two and leaves some
	(defq out 1)
	(while (< (* out 2) n) (setq out (* out 2)))
	out)

(defun nest-mids (boxes)
	; (nest-mids boxes) -> (doubles doubles doubles)
	;twice the middles of all of them, each way
	;as doubles, a single pushed to them would be its bits and not its worth
	(defq out (list (doubles) (doubles) (doubles)))
	(each (lambda (box) (each (# (push %0 (+ %1 %2))) out box (slice box +nest_box_hi -1))) (partition (nums-convert boxes (doubles)) +nest_box_size))
	out)

(defun nest-order (boxes)
	; (nest-order boxes) -> (num ...)
	;the things of so many boxes, +nest_box numbers each, in an order that
	;has near ones next to each other: cut in two the way they are spread
	;the most, as (nest-rows) will have them, and each half so again
	(defq mids (nest-mids boxes) out (list) todo (list (map (lambda (_) (!)) (first mids))))
	(while (defq some_ids (pop todo))
		(cond
			((<= (length some_ids) 2) (each (# (push out %0)) some_ids))
			(:t (defq most +double_-1 along :nil half (nest-first (length some_ids)))
				(each (lambda (mid)
						(defq all (map (# (elem-get mid %0)) some_ids) wide (- (reduce max all) (reduce min all)))
						(if (> wide most) (setq most wide along mid)))
					mids)
				(sort some_ids (lambda (a b)
					(defq p (elem-get along a) q (elem-get along b))
					(cond ((< p q) -1) ((> p q) 1) ((- a b)))))
				(push todo (slice some_ids half -1) (slice some_ids 0 half)))))
	out)

(defun nest-rows (ids)
	; (nest-rows (num ...)) -> floats
	;the rows of a nest of those things, in that order, their boxes yet to
	;be fitted. Of none it is one row that is never met
	(defq rows (floats) at 0 todo (list (length ids)) far (const (n2f 1000000)) close (const (n2f -1000000)))
	(while (defq n (pop todo))
		(defq row (/ (length rows) +nest_size) leaf 0 skip (+ row (max 1 (dec (* 2 n)))))
		(cond
			((= n 0))
			((= n 1) (setq leaf (inc (elem-get ids at)) at (inc at)))
			(:t (defq half (nest-first n)) (push todo (- n half) half)))
		(push rows far far far (n2f skip) close close close (n2f leaf)))
	rows)

(defun nest-length (rows)
	; (nest-length rows) -> num
	;how many rows it has
	(/ (length rows) +nest_size))

(defun nest-leaf (rows row)
	; (nest-leaf rows row) -> num
	;the thing a row is of, -1 for a box of others
	(dec (n2i (elem-get rows (+ (* row +nest_size) +nest_leaf)))))

(defun nest-row (rows row)
	; (nest-row rows row) -> (lo hi num)
	;the box of a row, and the thing it is of, -1 for a box of others
	(defq at (* row +nest_size) box (nums-convert (slice rows at (+ at +nest_size)) (doubles)))
	(list (slice box 0 +nest_skip) (slice box +nest_hi_x +nest_leaf) (nest-leaf rows row)))

(defun nest-singles (lohi)
	; (nest-singles doubles) -> floats
	;boxes as singles, +nest_box of each, each side as far out as it was or
	;a hair more, so what met it does still
	(cond
		((empty? lohi) (floats))
		(:t (defq out (nums-scale (nums-abs lohi) +nest_out) low (nums-convert (nums-sub lohi out) (floats)) high (nums-convert (nums-add lohi out) (floats)))
			(times (/ (length lohi) +nest_box_size)
				(defq at (+ (* (!) +nest_box_size) +nest_box_hi))
				(times +nest_box_hi (elem-set low (+ at (!)) (elem-get high (+ at (!))))))
			low)))

(defun nest-of (lohi &optional ids)
	; (nest-of doubles [(num ...)]) -> rows
	;a nest of boxes, +nest_box of each, in the order of ids, those near
	;each other together, or put in one if not said, (nest-order)
	(defq boxes (nest-singles lohi))
	(nest-fit (nest-rows (ifn ids (nest-order boxes))) boxes))

(defun nest-ray (rows from way far)
	; (nest-ray rows from way far) -> ((along id) ...)
	;the things whose boxes a line from a place meets, how far along a way,
	;0 if it starts in it, no further than that, the nearest first
	(defq out (list) row 0)
	(while (setq row (nest-met rows row from way far))
		(bind '(lo hi leaf) (nest-row rows row))
		(push out (list (ifn (ray-box from way lo hi far) +double_0) leaf))
		(++ row))
	(sort out (# (if (< (first %0) (first %1)) -1 1))))

(defun nest-within (rows low high)
	; (nest-within rows low high) -> (id ...)
	;the things whose boxes a box touches
	(defq out (list) row 0)
	(while (setq row (nest-touch rows row low high))
		(push out (nest-leaf rows row))
		(++ row))
	out)

(defun nest-thing (at turn shape big own &optional also stuff)
	; (nest-thing (x y z) turn num num num [num num]) -> doubles
	;a thing as it is sent: where it is and how it is turned, its shape by
	;where that begins among the shapes sent, how big it is made, two
	;numbers of the app's, and what it is of, if not what its shape says
	(cat (doubles (first at) (second at) (third at) (n2d shape)) turn (doubles (n2d big) (n2d own) (n2d (ifn also 0)) (n2d (ifn stuff 0)))))

(defun nest-links (rows)
	; (nest-links rows) -> floats
	;the +nest_link of each row, by where the boxes are now. As they move it is as
	;right, and may be slower
	(defq n (nest-length rows) links (floats) mid (lambda (row axis)
		(defq at (+ (* row +nest_size) axis))
		(+ (elem-get rows at) (elem-get rows (+ at +nest_hi_x)))))
	(times (* n +nest_link_size) (push links +float_0))
	(times n
		(defq row (!) at (* row +nest_link_size))
		(when (= (elem-get rows (+ (* row +nest_size) +nest_leaf)) +float_0)
			(when (< (defq first_row (inc row)) n)
				(defq skip (elem-get rows (+ (* first_row +nest_size) +nest_skip)) second_row (n2i skip) most +float_0 way (const (n2f +nest_way_x)))
				(each (lambda (axis)
						(defq by (- (mid second_row axis) (mid first_row axis)))
						(if (> (abs by) most) (setq most (abs by) way (n2f (* (if (< by +float_0) -1 1) (+ axis +nest_way_x))))))
					'(0 1 2))
				(elem-set links (+ at +nest_link_second) skip)
				(elem-set links (+ at +nest_link_way) way)
				(each (# (elem-set links (+ (* %0 +nest_link_size) +nest_link_up) (n2f row))) (list first_row second_row)))))
	links)

(defun nest-run (at rows links things)
	; (nest-run num rows links things) -> (head floats)
	;the head of a run that is put at so many floats on, and all of it: its
	;rows, its links and its things, (nest-thing) of each, one after another
	(defq links_at (+ at (length rows)))
	(list (floats (n2f at) (n2f (nest-length rows)) (n2f links_at) (n2f (+ links_at (length links))))
		(cat rows links (nums-convert things (floats)))))

(defun nest-sent (runs &optional round)
	; (nest-sent ((rows links things) ...) [(x y z)]) -> floats
	;all a shader goes through some nests by, ./nest.shader, a +nest_in each: their
	;heads, those not said of nothing, then each, (nest-run). A world may go round, so
	;far each way, about 0: all of the first two runs is in one round of it, and what is
	;over its side is there twice, once by each
	(defq heads (floats) at +nest_head_size parts (list))
	(each (lambda ((rows links things))
			(bind '(head body) (nest-run at rows links things))
			(setq heads (cat heads head) at (+ at (length body)))
			(push parts body)) runs)
	(while (< (length heads) +nest_round_at) (push heads +float_0))
	(setq heads (cat heads (nums-convert (ifn round (const (doubles +double_0 +double_0 +double_0))) (floats)) (const (floats +float_0))))
	(apply (const cat) (cat (list heads) parts)))

;module
(export-symbols '(nest-order nest-rows nest-length nest-leaf nest-row nest-singles nest-of nest-ray nest-within nest-thing nest-links nest-run nest-sent))
(env-pop)
