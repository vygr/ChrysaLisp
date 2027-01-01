;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, a match of it: which puzzle, the turns that mixed it, and those made
; since, gone through as the moves of any game at a table are,
; lib/table/match.inc. A move is a turn, by its number among its puzzle's.
;
; As text it is the puzzle, what mixed it and what was done, as cubes' turns are
; written: 3x3x3 | R U2 F' | F U2 R'
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/match.inc")
(import "./kinds.inc")

;how a game ends of itself
(enums +ended +ended_size
	(enum solved))

;what a game is from: a puzzle, and the turns that mixed it
(enums +game 0
	(enum kind mixed))

(defclass Match () (Table-match :mixed)
	; (Match) -> match
	;one that is not mixed yet
	(. this :start (list +kind_first '()) '())

	(defmethod :start (from moves)
		; (. match :start from moves) -> match
		;from :mixed, the puzzle it is of mixed afresh
		(.super this :start (if (eql from :mixed) (list (get :kind this) (. this :mix)) from) moves))

	(defmethod :mix ()
		; (. match :mix) -> (turn ...)
		;turns at random, as many as mix this puzzle well: none of a layer that the last was of, nor a third about one
		;axis, as those would be as good as fewer. A middle layer is not turned, which is as good as its two sides
		;turned, and with only two layers turning either is as good as turning the other. The corners alone of a
		;pyraminx are turned last, each or not
		(raise :kind :turns)
		(defq out (list) puzzle (twist-puzzle kind) corners (= puzzle +puzzle_pyraminx) two (or corners (= (elem-get (elem-get *twist_kinds* kind) +kind_side) 2))
			of (# (elem-get (elem-get turns %0) %1)) some_turns (filter (# (if corners (= (of %0 +turn_low) 2) (/= (of %0 +turn_low) 0))) (get :legal this)))
		(while (< (length out) (elem-get (elem-get *twist_kinds* kind) +kind_mixes))
			(defq turn (elem-get some_turns (random (length some_turns))) axis (of turn +turn_axis)
				last_one (last out) before (if (> (length out) 1) (elem-get out -3)))
			(unless (and last_one (= (of last_one +turn_axis) axis) (or two (= (of last_one +turn_layer) (of turn +turn_layer)) (and before (= (of before +turn_axis) axis))))
				(push out turn)))
		(if corners (each (lambda (way)
			(defq which (dec (random 3)))
			(if (/= which 0) (push out (some (# (and (= (of %0 +turn_low) 6) (= (of %0 +turn_step) which) (eql (of %0 +turn_way) way) %0)) (get :legal this))))) *pyraminx_ways*))
		out)

	(defmethod :set_up (from)
		; (. match :set_up (kind (turn ...))) -> match
		(bind '(kind mixed) from)
		(unless (eql kind (get :kind this))
			(bind '(pieces turns) (twist-made kind))
			(def this :kind kind :pieces pieces :turns turns))
		(def this :mind (reduce (lambda (out &ignore) (push out 0)) (get :pieces this) (nums)))
		(each (# (. this :make %0)) mixed)
		this)

	(defmethod :make (move)
		; (. match :make move) -> match
		(def this :mind (twist-turned (get :pieces this) (elem-get (get :turns this) move) (get :mind this)))
		this)

	(defmethod :moves ()
		; (. match :moves) -> (move ...)
		(map! (const !) '() 0 (length (get :turns this))))

	(defmethod :text (move)
		; (. match :text move) -> str
		(elem-get (elem-get (get :turns this) move) +turn_text))

	(defmethod :turn_named (text)
		; (. match :turn_named str) -> :nil | turn
		(some (# (if (eql (first %0) text) (!))) (get :turns this)))

	(defmethod :turn_of (layer steps)
		; (. match :turn_of num num) -> :nil | turn
		;the turn that takes a layer so many steps by the right hand, if that is not all the way round
		(defq all (twist-steps (get :kind this)) step (% (+ (% steps all) all) all) step (if (= step (dec all)) -1 step))
		(some (# (and (= (elem-get %0 +turn_layer) layer) (= (elem-get %0 +turn_step) step) (!))) (get :turns this)))

	(defmethod :back_of (turn)
		; (. match :back_of turn) -> turn
		;the one that undoes it
		(turn-back (get :turns this) turn))

	(defmethod :how ()
		; (. match :how) -> +ended
		(cond
			((empty? (second (get :from this))) +ended_not)
			((twist-solved? (get :pieces this) (get :mind this)) +ended_solved)
			(+ended_not)))

	(defmethod :black? () :nil)
	(defmethod :man (at) 0)
	(defmethod :men () '())

	(defmethod :write ()
		; (. match :write) -> str
		(raise :from :texts :kind)
		(cat (elem-get (elem-get *twist_kinds* kind) +kind_name) " | " (join (map (# (. this :text %0)) (second from)) " ") " | " (join texts " ")))

	(defmethod :read (text)
		; (. match :read text) -> :nil | word
		;a game as far as it can be read, and the word that is no puzzle or turn of it, if any
		(defq parts (map (# (split %0 " ")) (split text "|")) name (ifn (and (nempty? parts) (first (first parts))) "") wrong :nil
			kind (some (# (if (eql (first %0) name) (!))) *twist_kinds*))
		(ifn kind name
			(. this :start (list kind '()) '())
			(bind '(mixed made) (map (lambda (at)
					(reduce (lambda (out word)
							(cond
								(wrong out)
								((defq turn (. this :turn_named word)) (push out turn))
								((setq wrong word) out)))
						(if (> (length parts) at) (elem-get parts at) '()) (list))) '(1 2)))
			(. this :start (list kind mixed) made)
			wrong)))
