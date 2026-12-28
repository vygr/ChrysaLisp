(report-header "Lists: one in itself, copies, and who else has what is in them")

;a list that holds itself is printed the once
(defq lc_l (list 1))
(push lc_l lc_l)
(assert-eq "one in itself" "(1 ...)" (str lc_l))
(defq lc_a (list "a") lc_b (list lc_a))
(push lc_a lc_b)
(assert-eq "two in each other" {("a" (...))} (str lc_a))
(assert-eq "and the other from its side" {(("a" ...))} (str lc_b))
(pop lc_a) (pop lc_l)
(defq lc_twice (list 1 2))
(assert-eq "one held twice, not in itself, is printed each time" "((1 2) (1 2))" (str (list lc_twice lc_twice)))

;a copy is of the lists all the way down, and of nothing else
(defq lc_s (cat "s" "t") lc_from (list lc_s (list 1 (list lc_s)) lc_twice lc_twice) lc_to (copy lc_from))
(assert-list-eq "it holds the same" lc_from lc_to)
(assert-list-eq "a str in it is the one, a list is not, nor a list in that" '(:t :nil :nil)
	(list (eql (weak-ref (first lc_to)) (weak-ref lc_s))
		(eql (weak-ref (second lc_to)) (weak-ref (second lc_from)))
		(eql (weak-ref (last (second lc_to))) (weak-ref (last (second lc_from))))))
(push (second lc_to) 5)
(push (third lc_to) 5)
(assert-list-eq "so what is pushed on the copy's is not on it" '((1 ("st")) (1 2) (1 2)) (rest lc_from))
(assert-list-eq "and one it held twice is two" '((1 2 5) (1 2)) (slice lc_to 2 4))

;a list lives on in what holds it, an element in who took it
(defq lc_in (list 1 2) lc_out (list lc_in lc_in))
(setq lc_in :nil)
(defq lc_got (pop lc_out))
(setq lc_out :nil)
(assert-list-eq "one popped of a list that is gone" '(1 2) lc_got)
(defq lc_self (list (list 1) (list 2)))
(elem-set lc_self 0 (first lc_self))
(assert-list-eq "an element put where it is" '((1) (2)) lc_self)
(clear lc_self)
(assert-list-eq "cleared, and used again" '(3) (push lc_self 3))

;past the elements a list has room for in itself
(defq lc_long (list))
(times 5000 (push lc_long (list (!))))
(assert-list-eq "five thousand, the first, one in the middle and the last" '((0) (2500) (4999))
	(list (first lc_long) (elem-get lc_long 2500) (last lc_long)))
