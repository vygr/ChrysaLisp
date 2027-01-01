;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire, its solver: the jumps from any position that leave one marble.
;
; It goes a jump at a time, all the positions so many jumps on a level, each
; of them kept once, and of a level too big to keep those whose marbles are
; nearest the middle, by the squares of how far off they are. If a level has
; none, and nothing was ever left out, there is no way, and that is known. Few
; are kept to begin with, which does from the start of every board, then many.
;
; Depth first, with a table of what failed, was tried: from the start it is as
; quick, and from three to nine jumps on it is lost for minutes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "./boards.inc")
(import "./solve_names.inc")

;module
(env-push)

(ffi (cat (path-to-file) "solve") solve-do)
; (solve-do peg do what mem) -> num

(defq
	;how many of a level are kept, one after the other till it is known
	+solve_keeps `'(0x1000 ,+solve_keep_most)
	;how many positions are gone on from before the rest of the node has its turn
	+solve_slice 2048)

(defun solve-weights (which)
	; (solve-weights which) -> (num ...)
	;what a marble in each hole scores
	(defq mid (/ (dec (length (elem-get (elem-get *peg_boards* which) +peg_rows))) 2))
	(map (lambda (at)
			(defq x (- (logand at +square_file) mid) y (- (>> at +square_rank_bit) mid))
			(+ (* x x) (* y y)))
		(peg-holes which)))

(defun solve-scored (position weights)
	; (solve-scored bits (num ...)) -> position
	(+ position (<< (reduce! (# (+ %0 (if (bits? position (<< 1 (!))) %1 0))) (list weights) 0) +solve_score_at)))

(defun solve-none (bytes)
	; (solve-none bytes) -> nums
	(apply (const nums) (map! (lambda () 0) '() 0 (/ bytes +long_size))))

(defun solve-made (which weights)
	; (solve-made which (num ...)) -> peg
	;a search with the jumps of a board in it
	(defq jumps (reduce (lambda (out (from over to))
			(defq had (logior (<< 1 from) (<< 1 over)))
			(push out (logior had (<< 1 to)) had
				(<< (- (elem-get weights to) (elem-get weights from) (elem-get weights over)) +solve_score_at)))
			(peg-jumps which) (nums)))
	;none of the rest is anything yet, and after the jumps is one of none
	(setf (obj-set (str-alloc +solve_size) +str_data +solve_size
		(cat (solve-none +solve_jumps) jumps (solve-none (- +solve_size +solve_jumps (* (length jumps) +long_size))))) +solve_next 1))

(defun solve-levels (peg mem begun jumps)
	; (solve-levels peg mem position num) -> ((from count) ...)
	;the levels there are, the last that of one marble if there are so many more than jumps
	(defq levels (list) count 1)
	(setf-> peg (+solve_from 0) (+solve_count 1) (+solve_at 0) (+solve_cut 0))
	(buf-set mem +solve_mem_kept +type_long begun)
	(push levels (list 0 1))
	(while (and (> count 0) (<= (length levels) jumps))
		(while (> (solve-do peg +solve_do_grow +solve_slice mem) 0) (task-slice))
		(setq count (solve-do peg +solve_do_keep 0 mem))
		(if (> count 0) (push levels (list (getf peg +solve_from) count)))
		(task-slice))
	levels)

(defun solve-way (peg mem levels last_one)
	; (solve-way peg mem ((from count) ...) position) -> (jump ...)
	;from the last back to the first, by which jump each was come to
	(defq out (list))
	(reach (lambda ((from count))
			(setf-> peg (+solve_from from) (+solve_count count))
			(push out (solve-do peg +solve_do_back last_one mem))
			(setq last_one (getf peg +solve_found))
			(task-slice))
		(most levels))
	(reverse out))

(defun peg-solve (which position)
	; (peg-solve which bits) -> (+solved (move ...))
	;what can be done from a position, and how, to leave the last in the hole that was empty at the start if it may be
	(defq weights (solve-weights which) peg (solve-made which weights) holes (peg-holes which) jumps (dec (bitcnt position)) known +solved_not_found way '()
		home (<< 1 (find (elem-get (elem-get *peg_boards* which) +peg_empty) holes)) mem (buf (+ +solve_mem_kept (* (+ jumps 2) +solve_keep_most +long_size))))
	(unless mem (throw "No memory to solve with !" which))
	(some (lambda (keep)
			(setf peg +solve_keep keep)
			(defq levels (solve-levels peg mem (solve-scored position weights) jumps))
			(cond
				((> (length levels) jumps)
					(bind '(from count) (last levels))
					(defq ends (map! (# (buf-get mem (+ +solve_mem_kept (* (+ from (!)) +long_size)) +type_long)) '() 0 count) home (solve-scored home weights))
					(setq known +solved_way way (solve-way peg mem levels (if (find home ends) home (first ends)))))
				((= (getf peg +solve_cut) 0) (setq known +solved_no_way))))
		+solve_keeps)
	(defq jumps (peg-jumps which))
	(list known (map (lambda (jump)
			(bind '(from & to) (elem-get jumps jump))
			(+ (elem-get holes from) (<< (elem-get holes to) +move_to))) way)))

;module
(export-symbols '(peg-solve))
(env-pop)
