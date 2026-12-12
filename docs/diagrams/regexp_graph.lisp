;docs/lisp/searching.md: the graph a(b|c)*d compiles to, its elements in a
;row, each going on to the next unless it is a jump, a split going on by two
(defq s (dia-scene) +gw 50 +gh 46 +gap 10 +gy 140
	elems '(("0" "( 0" :group) ("1" "a" :test) ("2" "split" :split) ("3" "( 2" :group) ("4" "split" :split)
		("5" "b" :test) ("6" "jump" :split) ("7" "c" :test) ("8" ") 3" :group) ("9" "jump" :split)
		("10" "d" :test) ("11" ") 1" :group)))

(defun gx (i) (* i (+ +gw +gap)))
(defun gmid (i) (+ (gx i) (/ +gw 2)))

;the elements, a test blue, a split or a jump gold, a group's edge grey
(each (lambda ((n what kind))
		(dia-put s (sym (cat "e" n))
			(dia-box (list n what) +gw +gh (case kind (:test +dia_blue) (:split +dia_gold) (:t +dia_grey)) 12 :first)
			(gx (!)) +gy))
	elems)

;each on to the next, but a jump; a split's first way bold
(each (lambda (i)
		(defq x (+ (gx i) +gw) y (+ +gy (/ +gh 2)))
		(dia-shape s (cwb-d-line x y (+ x +gap) y) :stroke +dia_line
			:width (if (find i '(2 4)) 3.0 1.4) :cap1 :butt :cap2 :butt))
	'(0 1 2 3 4 5 7 8 10))

(defun way (from to h label)
	;a way of a split or a jump, from an element to another, over the row
	;by h if it goes on, under it if it goes back, its words over it
	(defq x1 (gmid from) x2 (gmid to) on (> to from)
		y1 (if on +gy (+ +gy +gh)) ty (if on (- y1 h) (+ y1 h)))
	(dia-shape s (cwb-d "M" x1 y1 "L" x1 ty x2 ty x2 y1) :stroke +dia_line :width 1.4
		:join :miter :cap1 :butt :cap2 :butt)
	(dia-shape s (if on
			(cwb-d "M" x2 y1 "L" (- x2 4) (- y1 9) (+ x2 4) (- y1 9) "Z")
			(cwb-d "M" x2 y1 "L" (- x2 4) (+ y1 9) (+ x2 4) (+ y1 9) "Z"))
		:fill +dia_line :stroke 0)
	(dia-say s label (+ (min x1 x2) 6) (if on (- ty 5) (+ ty 15)) 11))

(way 2 10 66 "the split's second way: no more of (b|c), on to d")
(way 6 8 44 "past c")
(way 4 7 22 "or c")
(way 9 2 26 "back to the split, for another")

(dia-say s "a(b|c)*d: a test takes a character, a split or a jump none; each goes on to the next, a jump to where it points," 0 16 12 :nil +dia_ink)
(dia-say s "a split by two ways, the bold one tried first: here into (b|c) again, and b before c" 0 34 12 :nil +dia_ink)
(dia-say s "( n and ) n note where a group starts and ends, in slot n; the whole pattern is group 0" 0 254 12 :nil +dia_ink)
(diagram "regexp_graph" (dia-scene-doc s))
