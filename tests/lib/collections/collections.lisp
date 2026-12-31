(report-header "Collections: many keys at once, and an order in which each comes after what it needs")

(import "lib/collections/collections.inc")

(defq cc_map (scatter (Fmap 1) :a 1 :b 2 :c 3))
(assert-list-eq "gathered by keys, by a list of them, by one there is none of, and by none"
	'((1 3) (1 3) (:nil) ())
	(list (gather cc_map :a :c) (gather cc_map '(:a :c)) (gather cc_map :d) (gather cc_map)))
(assert-list-eq "scattered by pairs, by a list of pairs, by keys and values, and none at all"
	'((1 2 3) (1 2 3) (1 2 3) (:nil :nil :nil))
	(map (# (gather %0 :a :b :c)) (list cc_map (scatter (Fmap 1) '(:a 1 :b 2 :c 3))
		(scatter (Fmap 1) '(:a :b :c) '(1 2 3)) (scatter (Fmap 1)))))
(assert-list-eq "into a set, by keys, and by a list of them" '((:a :b :nil) (:a :b :nil))
	(map (# (gather %0 :a :b :c)) (list (scatter (Fset 1) :a :b) (scatter (Fset 1) '(:a :b)))))
(assert-list-eq "transferred by keys, and by a list of them, one there is none of too" '((1 :nil 3 :nil) (1 :nil 3 :nil))
	(map (# (gather %0 :a :b :c :d)) (list (transfer cc_map (Fmap 1) :a :c :d) (transfer cc_map (Fmap 1) '(:a :c :d)))))

(defun cc-order (needs &rest roots)
	; (cc-order needs root ...) -> (sym ...)
	;the order of all that some need, by a map of what each needs
	(tsort roots (lambda (node) (ifn (. needs :find node) '()))))

(defq cc_needs (scatter (Fmap 1) :top '(:left :right) :left '(:base) :right '(:base :left)))
(assert-list-eq "none, one alone, a line, and one that two need, the once, before both"
	'(() (:base) (:base :left) (:base :left :right :top))
	(list (cc-order cc_needs) (cc-order cc_needs :base) (cc-order cc_needs :left) (cc-order cc_needs :top)))
(assert-list-eq "roots given twice, or needed by another, are there the once" '(4 4)
	(list (length (cc-order cc_needs :top :top)) (length (cc-order cc_needs :base :top :left))))
(assert-list-eq "two that need each other, and one that needs itself, end" '((:a :b) (:a))
	(list (sort (cc-order (scatter (Fmap 1) :a '(:b) :b '(:a)) :a)) (cc-order (scatter (Fmap 1) :a '(:a)) :a)))
