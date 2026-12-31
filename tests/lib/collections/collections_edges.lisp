(report-header "Collection Edges: empty maps and sets, keys of any type, one bucket")

(defq ce_m (Fmap) ce_count 0)
(. ce_m :erase 'a)
(. ce_m :each (lambda (k v) (++ ce_count)))
(assert-list-eq "an empty map, a key not there erased" '(:nil 0 :t () 0)
	(list (. ce_m :find 'a) (. ce_m :size) (. ce_m :empty?) (. ce_m :tolist) ce_count))
(defq ce_s (Fset))
(. ce_s :erase 'a)
(assert-list-eq "an empty set, the same" '(:nil 0 :t ()) (list (. ce_s :find 'a) (. ce_s :size) (. ce_s :empty?) (. ce_s :tolist)))

;a :nil value is stored, but can not be told from a missing key by :find
(. ce_m :insert 'n :nil)
(assert-list-eq "a :nil value, found and counted" '(:nil 1) (list (. ce_m :find 'n) (. ce_m :size)))

; --- keys of other types, a number and a string of it are different keys ---
(defq ce_m (scatter (Fmap) 1 :num "1" :str "" :empty (list 1 2) :list))
(assert-list-eq "a num, a str of it, an empty str and a list by what it holds" '(:num :str :empty :list 4)
	(list (. ce_m :find 1) (. ce_m :find "1") (. ce_m :find "") (. ce_m :find (list 1 2)) (. ce_m :size)))

; --- one bucket still works, by a resize down to it ---
(defq ce_m (Fmap 3))
(each! (# (. ce_m :insert (!) (* (!) (!)))) '() 0 50)
(. ce_m :resize 1)
(assert-list-eq "one bucket of 50, how many, the last and one not there" '(50 2401 :nil)
	(list (. ce_m :size) (. ce_m :find 49) (. ce_m :find 50)))

(assert-list-eq "an Lmap keeps the order they went in, one again where it was" '((a 3) (b 2))
	(. (scatter (Lmap) 'a 1 'b 2 'a 3) :tolist)) ;check off, a key again is what is tried

; --- scatter and gather ---
(test-cases
	(gather (scatter (Fmap) 'a 1 'b 2) 'a 'b 'c) '(1 2 :nil)
	;transfer copies the keys given, or a list of them, and gives the destination
	(gather (transfer (scatter (Fmap 11) 'a 10 'b 20 'c 30 'd 40) (Fmap 11) 'b 'd) 'a 'b 'd) '(:nil 20 40)
	(gather (transfer (scatter (Fmap 11) 'a 10 'b 20 'c 30 'd 40) (Fmap 11) '(a c)) 'a 'b 'c) '(10 :nil 30))
