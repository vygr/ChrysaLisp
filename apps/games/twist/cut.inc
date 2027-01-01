;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, the pieces of a puzzle that is not cut along the sides of a cube, a
; skewb's and a pyraminx's. Each is what is left of a block by a few planes, its
; edges rounded, with a tile on each side of it that is seen, that is what the
; other planes leave of a flat plate. And what casts the shade of a layer, all of
; the puzzle to one side of where that is cut.
;
; A plane is (way far): what is no further than that along the way is kept.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/shape.inc")
(import "lib/table/names.inc")
(import "./kinds.inc")

;module
(env-push)

(defq
	;half the gap between two blocks, how round their edges are, how far in from those of a side its tile is, how round
	;that is, half how thick, and how much of it is out of the block
	+cut_gap 0.35d +cut_round 3d +cut_tile_in 3.6d +cut_tile_round 2d +cut_tile_half 2d +cut_tile_out 1d
	;half a block that reaches over all of a puzzle: what is cut by a plane is cut by one of those, a side of it there
	+cut_block 400d)

(defun cut-planes (puzzle home)
	; (cut-planes +puzzle home) -> ((way far) ...)
	;those that leave a piece, where it is as the puzzle is solved
	(if (= puzzle +puzzle_skewb)
		(reduce (lambda (out way) (if (= (nums-dot way home) 1) (push out (list way 1))) out) *face_ways*
			;those through the middle, but not the one that only touches a corner of what is left
			(reduce (lambda (out at)
				(defq way (elem-get *skewb_ways* at) far (nums-dot way home))
				(if (< (abs far) 3) (push out (list (if (> far 0) (nums-scale way -1) way) 0)) out)) *skewb_held* (list)))
		(reduce (lambda (out way)
				(defq far (nums-dot way home) back (nums-scale way -1))
				(cond
					((= far 6) (push out (list back -5)))
					((= far 3) (push out (list back -1) (list way 5)))
					((= far 2) (push out (list back -1)))
					((= far -1) (push out (list back 3) (list way 1)))
					((push out (list back 3)))))
			*pyraminx_ways* (list))))

(defun cut-half (puzzle home)
	; (cut-half +puzzle home) -> (mid half)
	;the box round a piece, from its home
	(if (= puzzle +puzzle_skewb)
		(list (nums-scale (nums-convert home (doubles)) -0.5d) (nums-sub (const (doubles 1d 1d 1d)) (nums-scale (nums-abs (nums-convert home (doubles))) 0.5d)))
		(list (const (doubles 0d 0d 0d)) (if (find 3 (map (# (nums-dot %0 home)) *pyraminx_ways*)) (const (doubles 2d 2d 2d)) (const (doubles 1d 1d 1d))))))

(defun cut-turn (way)
	; (cut-turn way) -> quat
	;what takes x to a way of length 1
	(quat-between (const (doubles 1d 0d 0d)) way))

(defun cut-part (way far)
	; (cut-part way far) -> part
	;what is before it left by a plane, a way of length 1 and how far along that
	(nest-part +nest_kind_box +part_dark (list +cut_block +cut_block +cut_block) (nums-scale way (- far +cut_block)) +nest_join_both 0 (cut-turn way)))

(defun cut-piece (puzzle unit piece)
	; (cut-piece +puzzle unit piece) -> shape
	;a piece about its home, so big to a length of the puzzle's, and its tiles
	(bind '(home stickers) piece)
	(bind '(mid half) (cut-half puzzle home))
	(defq mid (nums-scale mid unit) half (nums-scale half unit)
		out_half (nums-add half (doubles +cut_tile_out +cut_tile_out +cut_tile_out))
		;each from the home, a way of length 1
		planes (map (lambda ((way far))
			(defq long_way (vec-length (nums-convert way (doubles))))
			(list (nums-scale (nums-convert way (doubles)) (/ 1d long_way)) (/ (* unit (n2d (- far (nums-dot way home)))) long_way))) (cut-planes puzzle home)))
	(apply (const nest-shape) (cat (list (nest-planes +part_dark mid half +cut_round (map (lambda ((way far)) (list way (- far +cut_gap))) planes)))
		(map (lambda ((way colour))
			(defq out (vec-norm (nums-convert way (doubles))) top (some (lambda ((way far)) (if (> (nums-dot way out) 0.999d) far)) planes) high (+ top +cut_tile_out))
			(nest-planes (+ +part_white_body colour) mid out_half +cut_tile_round
				(reduce (lambda (sides (way far))
						;where another plane comes to this side, and in from there along the side
						(defq lean (nums-dot way out) flat (sqrt (max 0d (- 1d (* lean lean)))))
						(if (< flat 0.001d) sides
							(push sides (list (nums-scale (nums-sub way (nums-scale out lean)) (/ 1d flat)) (- (/ (- far (* top lean)) flat) +cut_tile_in)))))
					planes (list (list out high) (list (nums-scale out -1d) (- (* 2d +cut_tile_half) high))))))
			stickers))))

(defun cut-hull (kind unit in &optional way far)
	; (cut-hull kind unit in [way far]) -> shape
	;all of a puzzle as what casts its shade, its sides so far in and no edge of it round; and if said only what of that
	;is no further along a way, of length 1
	(defq big (* unit (if (= (twist-puzzle kind) +puzzle_pyraminx) 3d 1d)))
	(apply (const nest-shape) (cat (list (nest-part +nest_kind_box +part_dark (list big big big)))
		(map (lambda ((way far))
			(defq long_way (vec-length (nums-convert way (doubles))))
			(cut-part (nums-scale (nums-convert way (doubles)) (/ 1d long_way)) (- (/ (* unit (n2d far)) long_way) in))) (twist-sides kind))
		(if way (list (cut-part way far)) '()))))

(defun cut-join (kind unit in way at half turn)
	; (cut-join kind unit in way at half quat) -> shape
	;what is in a puzzle however much of a turn there is between its two sides of a cut, so far to each side of that, a
	;way of length 1 and how far along it: with its sides as they are, and as they are turned
	(defq puzzle (twist-puzzle kind) across (* unit (if (= puzzle +puzzle_pyraminx) 6d 2d))
		sides (reduce (lambda (out (side far))
			(defq long_way (vec-length (nums-convert side (doubles))) side (nums-scale (nums-convert side (doubles)) (/ 1d long_way)))
			(if (< (abs (nums-dot side way)) 0.999d) (push out (list side (- (/ (* unit (n2d far)) long_way) in))) out)) (twist-sides kind) (list)))
	;of a cube two sides across from each other are one slab
	(if (= puzzle +puzzle_skewb) (setq sides (map (# (elem-get sides %0)) (list +face_up +face_front +face_right))))
	(defq part (if (= puzzle +puzzle_skewb)
		(lambda (side far) (nest-part +nest_kind_box +part_dark (list far +cut_block +cut_block) :nil +nest_join_both 0 (cut-turn side)))
		(lambda (side far) (cut-part side far))))
	(apply (const nest-shape) (cat (list (nest-part +nest_kind_box +part_dark (list half across across) (nums-scale way at) :nil :nil (cut-turn way)))
		(map (lambda ((side far)) (part side far)) sides) (map (lambda ((side far)) (part (quat-vec3-rot turn side) far)) sides))))

;module
(export-symbols '(cut-piece cut-hull cut-join))
(env-pop)
