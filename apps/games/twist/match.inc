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
		;turned, and with only two layers turning either is as good as turning the other
		(raise :kind :turns)
		(defq out (list) some_turns (filter (# (/= (elem-get (elem-get turns %0) +turn_low) 0)) (get :legal this)) two (= (elem-get (elem-get *twist_kinds* kind) +kind_side) 2))
		(while (< (length out) (elem-get (elem-get *twist_kinds* kind) +kind_mixes))
			(defq turn (elem-get some_turns (random (length some_turns))) layer (# (slice (elem-get turns %0) +turn_low (inc +turn_high))) axis (# (elem-get (elem-get turns %0) +turn_axis))
				last_one (last out) before (if (> (length out) 1) (elem-get out -3)))
			(unless (and last_one (= (axis last_one) (axis turn)) (or two (. this :same_layer? last_one turn) (and before (= (axis before) (axis turn)))))
				(push out turn)))
		out)

	(defmethod :same_layer? (one other)
		; (. match :same_layer? turn turn) -> :t | :nil
		(raise :turns)
		(defq where (# (* (elem-get (elem-get turns %0) +turn_low) (reduce (const +) (elem-get (elem-get turns %0) +turn_way) 0))))
		(and (= (elem-get (elem-get turns one) +turn_axis) (elem-get (elem-get turns other) +turn_axis)) (= (where one) (where other))))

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

	(defmethod :turn_about (axis place quarters)
		; (. match :turn_about axis place num) -> :nil | turn
		;the turn that takes the layer so far along x, y or z so many quarters round that, 1 to 3, by the right hand
		(defq want (elem-get '(0 1 2 -1) quarters))
		(some (lambda ((& way low & & angle &ignore))
				(defq sign (elem-get way axis) by (n2i (floor (+ (/ (* angle (n2d sign)) +double_hpi) 0.5d))))
				(and (/= sign 0) (= (* low sign) place) (or (= by want) (= 2 (abs by) want)) (!)))
			(get :turns this)))

	(defmethod :back_of (turn)
		; (. match :back_of turn) -> turn
		;the one that undoes it: of the three of a layer, one after the other, the first and second do each other
		(+ (* (/ turn 3) 3) (elem-get '(1 0 2) (% turn 3))))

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
