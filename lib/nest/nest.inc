;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Boxes in boxes, so what is near a place, or on a line, is found with
; no look at all the rest: ./names.inc says how one is laid out.
;
; Which box is in which goes by how many there are and no more, so as
; things move it is only fitted to them again, (nest-fit), and what order
; they are in and where they are cut, (nest-cut), may be worked out now
; and then: an old one is as right, and slower.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "./names.inc")

(ffi (path-to-absolute "./nest_fit") nest-fit)
; (nest-fit rows boxes) -> rows
;each box of a nest made the least that has all in it, by where the things
;are now, a floats of +nest_box of each. In VP, ./lisp.vp

(ffi (path-to-absolute "./nest_parted") nest-parted)
; (nest-parted boxes room out) -> out
;the things of so many boxes put in an order for a nest, and after them how many of each
;box of others are in the first of its two, for (nest-cut). room is a nums of +nest_room
;for each and as many more, to work in, and out one of two for each. In VP

(ffi (path-to-absolute "./nest_linked") nest-linked)
; (nest-linked rows links) -> links
;the +nest_link of each row put in a floats as long as the rows, and the rows of
;others told which way their two are. In VP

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

(defun nest-cut (boxes)
	; (nest-cut boxes) -> (ids firsts)
	;the things of so many boxes, +nest_box numbers each, in an order that has near ones next
	;to each other, and how many of each box of others are in the first of its two, both a
	;nums, for (nest-rows): cut where the two have the least side, each by how many are in
	;it, so that a ray looks in the fewest: a big thing is by itself and not in with small ones
	(defq n (/ (length boxes) +nest_box_size))
	(cond
		((= n 0) (list (nums) (nums)))
		(:t (defq out (nest-parted boxes (fill (nums) (* (inc n) +nest_room) 0) (fill (nums) (* n 2) 0)))
			(list (slice out 0 n) (slice out n (dec (* 2 n)))))))

(defun nest-rows (ids firsts)
	; (nest-rows ids firsts) -> floats
	;the rows of a nest of those things, in that order, and with so many of each box of others
	;in the first of its two, (nest-cut), their boxes yet to be fitted. Of none it is one row
	;that is never met
	(defq rows (floats) at 0 cuts 0 todo (list (length ids)) far (const (n2f 1000000)) close (const (n2f -1000000)))
	(while (defq n (pop todo))
		(defq row (/ (length rows) +nest_size) leaf 0 skip (+ row (max 1 (dec (* 2 n)))))
		(cond
			((= n 0))
			((= n 1) (setq leaf (inc (elem-get ids at)) at (inc at)))
			(:t (defq half (elem-get firsts cuts)) (++ cuts) (push todo (- n half) half)))
		(push rows far far far (n2f skip) close close close (n2f leaf)))
	rows)

(defun nest-length (rows)
	; (nest-length rows) -> num
	;how many rows it has
	(/ (length rows) +nest_size))

(defun nest-leaf (rows row)
	; (nest-leaf rows row) -> num
	;the thing a row is of, -1 for a box of others
	(max -1 (dec (n2i (elem-get rows (+ (* row +nest_size) +nest_leaf))))))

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

(defun nest-of (lohi)
	; (nest-of doubles) -> rows
	;a nest of boxes, +nest_box of each, (nest-cut)
	(defq boxes (nest-singles lohi))
	(nest-fit (apply (const nest-rows) (nest-cut boxes)) boxes))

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
	;the links of each row, +nest_link_size of them, by where the boxes are now, and the
	;rows of others told which way their two are. As they move it is as right, and may be slower
	(if (empty? rows) (floats) (nest-linked rows (cat rows))))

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
(export-symbols '(nest-cut nest-rows nest-length nest-leaf nest-row nest-singles nest-of nest-ray nest-within nest-thing nest-links nest-run nest-sent))
(env-pop)
