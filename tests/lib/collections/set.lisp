;assures lib/collections/fset lib/collections/lset
(report-header "Sets: each method of Fset, Xset and Lset")

(import "lib/collections/fset.inc")
(import "lib/collections/lset.inc")

(defun ts-keys (s)
	; the members of a set, in order
	(sort (. s :tolist)))

(defun ts-kind (name made)
	; what every kind has its own code for
	(defq s (made) a_key (cat "A" ""))
	(.-> s (:insert a_key) (:insert "A") (:insert "B") (:erase "B"))
	(assert-list-eq (cat name " in, in again, out, how many") '("A" :nil 1)
		(list (. s :find "A") (. s :find "B") (. s :size)))
	(assert-list-eq (cat name " inserted, new and not") '(:t :nil 2)
		(list (if (. s :inserted "B") :t) (. s :inserted "A") (. s :size)))
	;the one object for each text
	(defq c_key (cat "C" ""))
	(assert-list-eq (cat name " intern, there and not") '("A" :t 3)
		(list (. s :intern "A")
			(progn (. s :intern c_key) (eql (weak-ref c_key) (weak-ref (. s :intern (cat "C" "")))))
			(. s :size)))

	;some stops at the first that is not :nil, and gives it
	(defq items (list) seen 0)
	(. s :each (lambda (i) (push items i)))
	(assert-list-eq (cat name " each has them all, as tolist does") '(("A" "B" "C") ("A" "B" "C"))
		(list (sort items) (ts-keys s)))
	(assert-list-eq (cat name " some, one found, how many looked at, and none") '(:t 1 :nil)
		(list (if (find (. s :some (lambda (i) (++ seen) i)) items) :t) seen (. s :some (lambda (i) :nil))))

	(defq s2 (made))
	(.-> s2 (:insert "B") (:insert "D"))
	(assert-list-eq (cat name " intersect") '("B") (ts-keys (. (. s :copy) :intersect s2)))

	;a copy has the members themselves, a deep copy a copy of each, which of
	;an array is the array
	(defq val_list (list 1 2) val_nums (nums 10 20) s3 (made))
	(.-> s3 (:insert val_list) (:insert val_nums))
	(defq s4 (. s3 :copy) s5 (. s3 :deep_copy))
	(. s4 :insert "D")
	(assert-list-eq (cat name " a copy, set apart, of the same members") '(:nil "D" :t :t)
		(list (. s3 :find "D") (. s4 :find "D") (eql (weak-ref val_list) (weak-ref (. s4 :find val_list)))
			(eql (weak-ref val_nums) (weak-ref (. s4 :find val_nums)))))
	(assert-list-eq (cat name " a deep copy, a list of its own, the same array") '((1 2) :nil :t)
		(list (. s5 :find val_list) (eql (weak-ref val_list) (weak-ref (. s5 :find val_list)))
			(eql (weak-ref val_nums) (weak-ref (. s5 :find val_nums)))))

	(defq s6 (. s :move))
	(assert-list-eq (cat name " moved, and what is left") '(("A" "B" "C") :nil :t 0)
		(list (ts-keys s6) (. s6 :empty?) (. s :empty?) (. s :size)))
	(. s6 :resize 23)
	(assert-list-eq (cat name " resized, each found, then emptied") '("A" "B" "C" :t)
		(list (. s6 :find "A") (. s6 :find "B") (. s6 :find "C") (. (. s6 :empty) :empty?)))

	;empty with a count, a part at a time, as good as ever meanwhile
	(defq e (made) steps 0)
	(each! (# (. e :insert (str (!)))) '() 0 100)
	(assert-list-eq (cat name " emptied in parts, more, fewer, one put in, none left, in parts, none of none") '(:t :t "new" 0 :t :nil)
		(list (. e :empty 30) (< (. e :size) 100) (. (. e :insert "new") :find "new")
			(progn (while (. e :empty 30) (++ steps)) (. e :size)) (> steps 1) (. e :empty 30))))

(ts-kind "Fset" (lambda () (Fset 11)))
(ts-kind "Xset" (lambda () (Xset 11)))
(ts-kind "Lset" (const Lset))

(assert-eq "an Xset by a hash and a compare of its own" "World"
	(. (. (Xset 11 (# (eql (to-lower %0) (to-lower %1))) (# (hash (to-lower %0)))) :insert "World") :find "WORLD"))

;the rest of the algebra is the one code for every kind, and the other may
;be of any
(defun ts-of (s &rest keys)
	(each (# (. s :insert %0)) keys)
	s)
(defun ts-nums (s) (sort (. s :tolist) (const -)))
(defq ts_self (ts-of (Fset) 1))
(assert-list-eq "union, difference and not_intersect, with an Lset" '((1 2 3) (1) (1 3))
	(list (ts-nums (. (ts-of (Fset 5) 1 2) :union (ts-of (Lset) 2 3)))
		(ts-nums (. (ts-of (Fset 5) 1 2) :difference (ts-of (Lset) 2 3)))
		(ts-nums (. (ts-of (Fset 5) 1 2) :not_intersect (ts-of (Lset) 2 3)))))
(assert-list-eq "an Lset's intersect with an Xset" '(3) (ts-nums (. (ts-of (Lset) 2 3) :intersect (ts-of (Xset 5) 3 4))))
(assert-list-eq "with none, union either way, intersect and difference" '((1) (1) () (1))
	(list (ts-nums (. (ts-of (Fset) 1) :union (Fset))) (ts-nums (. (Fset) :union (ts-of (Fset) 1)))
		(ts-nums (. (ts-of (Fset) 1) :intersect (Fset))) (ts-nums (. (ts-of (Fset) 1) :difference (Fset)))))
(assert-list-eq "with itself, union, intersect and difference" '((1) (1) ())
	(list (ts-nums (. ts_self :union ts_self)) (ts-nums (. ts_self :intersect ts_self))
		(ts-nums (. ts_self :difference ts_self))))
