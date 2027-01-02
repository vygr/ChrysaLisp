;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, what its solvers ask of a puzzle: facts of it, each marks put on some of
; its places or of its sides, which a turn only puts in another order; and the
; turns of a way to the end, put together.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./kinds.inc")

;a fact of a puzzle: its places, ((place way) ...), way :nil for all of a place; what a mark on each is worth, so that
;all of them together are one num; the num of every way it can be, by its number; and what each turn makes of each, way
;after way
(enums +fact 0
	(enum places worths keys table))

(defq
	;so many ways of a fact are gone through before the rest of the node has its turn
	+fact_slice 128)

;module
(env-push)

(defun turning-back (which)
	; (turning-back num) -> num
	;the one of *turnings* that undoes another
	(some (# (if (= (turning-then which %0) 0) %0)) (map! (const !) '() 0 +turnings)))

(defun place-names (places)
	; (place-names ((place way) ...)) -> (str ...)
	(map (# (str (list (first %0) (second %0)))) places))

(defun fact-orders (places turns all_turns)
	; (fact-orders ((place way) ...) (turn ...) (turn ...)) -> (order ...)
	;what each turn does to the marks on some places, as (splice) has it: where what is at each after it was before
	(defq names (place-names places))
	(map (lambda (at)
			(defq turn (elem-get all_turns at) back (elem-get *turnings* (turning-back (elem-get turn +turn_by))))
			(reduce (lambda (out (place way))
					(defq from (!))
					(if (<= (elem-get turn +turn_low) (nums-dot (elem-get turn +turn_way) place) (elem-get turn +turn_high))
						(setq from (find (str (list (turned back place) (if way (turned back way)))) names)))
					(push out from (inc from) 0 0))
				places (nums)))
		turns))

(defun order-of-all (orders)
	; (order-of-all (order ...)) -> order
	;the one that does what some do one after the other
	(defq none (nums) at (reduce (lambda (out order) (splice out none order)) orders (reduce! (lambda (out &ignore) (push out (!))) (list (first orders)) (nums) 0 (/ (length (first orders)) 4))))
	(reduce (# (push %0 %1 (inc %1) 0 0)) at (nums)))

(defun fact-made (places marks moves all_turns)
	; (fact-made ((place way) ...) nums (turn|(turn ...) ...) (turn ...)) -> fact
	;by the moves that may be made, a turn by its number each, or a few of them in a row
	(defq orders (fact-orders places (map! (const !) '() 0 (length all_turns)) all_turns)
		orders (map (# (if (num? %0) (elem-get orders %0) (order-of-all (map (# (elem-get orders %0)) %0)))) moves)
		base (inc (reduce (const max) marks 0)) worth 1 worths (reduce (lambda (out &ignore) (push out worth) (setq worth (* worth base)) out) marks (nums))
		;a map goes by the one num of them, which is quicker to find than they are
		numbers (Fmap 16384) ways (list marks) keys (nums (nums-dot marks worths)) table (nums) none (nums) at 0)
	(. numbers :insert (first keys) 0)
	(while (< at (length ways))
		(defq way (elem-get ways at))
		(each (lambda (order)
				(defq to (splice way none order) key (nums-dot to worths) number (. numbers :find key))
				(unless number
					(. numbers :insert key (setq number (length ways)))
					(push ways to)
					(push keys key))
				(push table number))
			orders)
		;a move may be a few hundred runs of turns, and each way is tried with all of them
		(if (= (% (++ at) +fact_slice) 0) (task-slice)))
	(list places worths keys table))

(defun turns-joined (way turns)
	; (turns-joined (turn ...) (turn ...)) -> (turn ...)
	;two of the one layer made one or none, those about the one axis between them or not, as they may be made in any order
	(defq quarters (# (elem-get '(1 3 2) (% %0 +turn_to_size))) axis (# (elem-get (elem-get turns %0) +turn_axis)))
	(reduce (lambda (out turn)
			(defq at (dec (length out)))
			(while (and (>= at 0) (= (axis (elem-get out at)) (axis turn)) (/= (turn-layer (elem-get out at)) (turn-layer turn))) (-- at))
			(cond
				((and (>= at 0) (= (turn-layer (elem-get out at)) (turn-layer turn)))
					(defq many (logand (+ (quarters (elem-get out at)) (quarters turn)) 3) out (cat (slice out 0 at) (slice out (inc at) -1)))
					(if (= many 0) out (push out (+ (* (turn-layer turn) +turn_to_size) (elem-get `(0 ,+turn_to_right ,+turn_to_half ,+turn_to_left) many)))))
				((push out turn))))
		way (list)))

;module
(export-symbols '(turning-back place-names fact-orders fact-made turns-joined))
(env-pop)
