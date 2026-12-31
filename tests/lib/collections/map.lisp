;assures lib/collections/fmap lib/collections/emap lib/collections/xmap lib/collections/lmap
(report-header "Maps: each method of Fmap, Emap, Xmap and Lmap")

(defun tm-keys (m)
	; the keys of a map, in order
	(sort (map (const first) (. m :tolist))))

(defun tm-kind (name made)
	; what every kind has its own code for
	(defq m (made) called 0 called_with (lambda () (++ called) 100))
	(.-> m (:insert 'a 1) (:insert 'a 2) (:insert 'b 3) (:erase 'b))
	(assert-list-eq (cat name " in, in again, out, updated there and not, and how many") '(2 :nil 12 20 12 20 2)
		(list (. m :find 'a) (. m :find 'b) (. m :update 'a (# (+ %0 10))) (. m :update 'c (# (ifn %0 20)))
			(. m :find 'a) (. m :find 'c) (. m :size)))
	(assert-list-eq (cat name " memoize makes it the once") '(100 100 100 1)
		(list (. m :memoize 'd called_with) (. m :memoize 'd called_with) (. m :find 'd) called))

	;some stops at the first that is not :nil, and gives it
	(defq keys (list) seen 0)
	(. m :each (lambda (k v) (push keys (list k v))))
	(assert-list-eq (cat name " each has them all, as tolist does") '((a 12) (c 20) (d 100)) (sort keys (# (cmp (first %0) (first %1)))))
	(assert-list-eq (cat name " some, one found, how many looked at, and none") '(:t 1 :nil)
		(list (if (find (. m :some (lambda (k v) (++ seen) k)) (tm-keys m)) :t) seen (. m :some (lambda (k v) :nil))))

	;a copy has the values themselves, a deep copy a copy of each, which of
	;an array is the array
	(defq val_list (list 1 2) val_nums (nums 10 20))
	(.-> m (:insert 'l val_list) (:insert 'n val_nums))
	(defq m2 (. m :copy) m3 (. m :deep_copy))
	(. m2 :insert 'a 99)
	(assert-list-eq (cat name " a copy, set apart, of the same values") '(12 99 :t :t)
		(list (. m :find 'a) (. m2 :find 'a) (eql (weak-ref val_list) (weak-ref (. m2 :find 'l)))
			(eql (weak-ref val_nums) (weak-ref (. m2 :find 'n)))))
	(assert-list-eq (cat name " a deep copy, a list of its own, the same array") '((1 2) :nil :t)
		(list (. m3 :find 'l) (eql (weak-ref val_list) (weak-ref (. m3 :find 'l)))
			(eql (weak-ref val_nums) (weak-ref (. m3 :find 'n)))))

	(defq m4 (. m :move))
	(assert-list-eq (cat name " moved, and what is left") '((a c d l n) :nil :t 0)
		(list (tm-keys m4) (. m4 :empty?) (. m :empty?) (. m :size)))
	(. m4 :resize 23)
	(assert-list-eq (cat name " resized, each found, then emptied") '(12 20 100 :t)
		(list (. m4 :find 'a) (. m4 :find 'c) (. m4 :find 'd) (. (. m4 :empty) :empty?))))

(tm-kind "Fmap" (lambda () (Fmap 11)))
(tm-kind "Emap" (lambda () (Emap 11)))
(tm-kind "Xmap" (lambda () (Xmap 11)))
(tm-kind "Lmap" (const Lmap))

;empty with a count, a part at a time, as good as ever meanwhile
(defun tm-parts (made)
	; more to come, some gone, one put in found, none left, in parts, none of none
	(defq m (made) steps 0)
	(each! (# (. m :insert (sym (str "k" (!))) (!))) '() 0 100)
	(list (. m :empty 30) (< (. m :size) 100) (. (. m :insert 'new 7) :find 'new)
		(progn (while (. m :empty 30) (++ steps)) (. m :size)) (> steps 1) (. m :empty 30)))
(assert-list-eq "Fmap emptied in parts" '(:t :t 7 0 :t :nil) (tm-parts (lambda () (Fmap 11))))
(assert-list-eq "Xmap emptied in parts" '(:t :t 7 0 :t :nil) (tm-parts (lambda () (Xmap 11))))
(assert-list-eq "Lmap emptied in parts" '(:t :t 7 0 :t :nil) (tm-parts (const Lmap)))
;an emap's env is let go of as one
(defq tm_e (scatter (Emap 11) 'a 1 'b 2))
(assert-list-eq "Emap emptied whole, whatever the count" '(:nil 0) (list (. tm_e :empty 1) (. tm_e :size)))

(assert-eq "an Xmap by a hash and a compare of its own" 123
	(. (. (Xmap 11 (# (eql (to-lower %0) (to-lower %1))) (# (hash (to-lower %0)))) :insert "Hello" 123) :find "HELLO"))

;a :nil is kept as any other, not made again
(each (lambda (name m)
		(defq called 0 called_with (lambda () (++ called) :nil))
		(assert-list-eq (cat name " memoize of :nil") '(:nil :nil 1)
			(list (. m :memoize 'd called_with) (. m :memoize 'd called_with) called)))
	'("Lmap" "Fmap") (list (Lmap) (Fmap 11)))

;entries let go of by what they are, the one method for every kind
(defq tm_m (Fmap 11))
(each (# (. tm_m :insert %0 (* %0 10))) '(1 2 3 4 5 6))
(assert-list-eq ":drop by the key gives those that went, by the value too, and none if none is" '((2 4 6) (5) ())
	(list (sort (. tm_m :drop (lambda (key &) (= (% key 2) 0))) (const -))
		(. tm_m :drop (lambda (& val) (= val 50))) (. tm_m :drop (lambda (& val) (= val 50)))))
(assert-list-eq "and those stay that were not said" '(1 3) (sort (map (const first) (. tm_m :tolist)) (const -)))
