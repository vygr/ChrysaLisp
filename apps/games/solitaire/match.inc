;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Solitaire, a game as it is played, lib/table/match.inc: a marble jumps over
; the one next to it into an empty hole, and that one is taken. It is ended by
; the last one left.
;
; A move is a number as a table has it, its two holes by their squares. As text
; a game is its board's name and its moves, d2-d4, the hole's file and its rank.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")
(import "./boards.inc")

;how it ends: no more can be taken, or there is only the one left, and that may be in the hole that was empty
(enums +ended +ended_size
	(enum stuck one home))

(defq +files "abcdefghi" +file_ranks "123456789")

(defun hole-text (at)
	; (hole-text at) -> str
	(cat (elem-get +files (hole-file at)) (elem-get +file_ranks (hole-rank at))))

(defclass Match () (Table-match +peg_first)
	; (Match) -> match
	(. this :start (get :opens this) (list))

	(defmethod :set_up (from)
		; (. match :set_up which) -> match
		;a game is from a board, all of its holes full but one, and a new one after it is on that board too
		(unless (eql from (get :which this))
			(def this :which from :opens from :holes (peg-holes from) :jumps (peg-jumps from)))
		(def this :mind (peg-start from))
		this)

	(defmethod :jump (move)
		; (. match :jump move) -> (from over to)
		(raise :holes :jumps)
		(defq from (find (table-move-from move) holes) to (find (table-move-to move) holes))
		(some (# (and (= (elem-get %0 +jump_from) from) (= (elem-get %0 +jump_to) to) %0)) jumps))

	(defmethod :make (move)
		; (. match :make move) -> match
		(def this :mind (reduce (# (logxor %0 (<< 1 %1))) (. this :jump move) (get :mind this)))
		this)

	(defmethod :moves ()
		; (. match :moves) -> (move ...)
		(raise :mind :holes :jumps)
		(reduce (lambda (out (from over to))
				(if (and (bits? mind (<< 1 from)) (bits? mind (<< 1 over)) (not (bits? mind (<< 1 to))))
					(push out (+ (elem-get holes from) (<< (elem-get holes to) +move_to)))
					out)) jumps (list)))

	(defmethod :text (move)
		; (. match :text move) -> str
		(cat (hole-text (table-move-from move)) "-" (hole-text (table-move-to move))))

	(defmethod :left ()
		; (. match :left) -> num
		;how many marbles there are
		(bitcnt (get :mind this)))

	(defmethod :how ()
		; (. match :how) -> +ended
		(cond
			((= (. this :left) 1)
				(if (/= (. this :man (peg-empty (get :which this))) 0) +ended_home +ended_one))
			((empty? (get :legal this)) +ended_stuck)
			(+ended_not)))

	(defmethod :lost? (ended)
		; (. match :lost? +ended) -> :t | :nil
		(= ended +ended_stuck))

	(defmethod :black? () :nil)

	(defmethod :man (at)
		; (. match :man at) -> 0 | 1
		(defq hole (find at (get :holes this)))
		(if (and hole (bits? (get :mind this) (<< 1 hole))) 1 0))

	(defmethod :leaps (own man at)
		; (. match :leaps own man at) -> ()
		;every move is a leap, with nowhere to come down between
		'())

	(defmethod :men ()
		; (. match :men) -> ((own man at slot) ...)
		;a marble's slot is how many were taken before it
		(raise :holes)
		(defq on (map (# (if (/= %0 0) (!))) (get :began this)) out (list) slot 0)
		(each! (lambda (move)
				(defq from (table-move-from move) over (elem-get holes (elem-get (. this :jump move) +jump_over)))
				(push out (list (elem-get on over) 1 :nil slot))
				(++ slot)
				(elem-set on (table-move-to move) (elem-get on from))
				(elem-set on from :nil)
				(elem-set on over :nil))
			(list (get :moves this)) 0 (get :at this))
		(reduce (# (if %1 (push %0 (list %1 1 (!) 0)) %0)) on out))

	(defmethod :write ()
		; (. match :write) -> str
		(join (cat (list (elem-get (elem-get *peg_boards* (get :which this)) +peg_name)) (get :texts this)) " "))

	(defmethod :read (text)
		; (. match :read text) -> :nil | word
		;a game as far as it can be read, and the word that is no board or move, if any
		(defq words (split text " ") wrong :nil
			which (some (# (if (eql (elem-get %0 +peg_name) (first words)) (!))) *peg_boards*))
		(cond
			((not which) (if (empty? words) "" (first words)))
			(:t (. this :start which (list))
				(some! (lambda (word)
						(if (defq move (some (# (if (eql (. this :text %0) word) %0)) (get :legal this)))
							(progn (. this :play move) :nil)
							(setq wrong word)))
					(list words) :nil 1)
				wrong))))
