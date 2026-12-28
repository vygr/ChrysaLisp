;assures lib/collections/fmap lib/collections/emap lib/collections/xmap lib/collections/lmap
(report-header "Maps: Fmap, Emap, Xmap, Lmap")

(defmacro test-map-variety (name constructor)
	`(progn
		(report-header (cat "Map: " ,name))
		(defq m (,constructor))

		; insert / find
		(. m :insert 'a 1)
		(assert-eq (cat ,name " find existing") 1 (. m :find 'a))
		(assert-eq (cat ,name " find missing") :nil (. m :find 'b))

		; update
		(assert-eq (cat ,name " update existing return") 11 (. m :update 'a (lambda (v) (+ v 10))))
		(assert-eq (cat ,name " update existing find") 11 (. m :find 'a))
		(assert-eq (cat ,name " update missing return") 20 (. m :update 'b (lambda (v) (if v v 20))))
		(assert-eq (cat ,name " update missing find") 20 (. m :find 'b))

		; memoize
		(defq call_count 0)
		(defq slow_gen (lambda () (++ call_count) 100))
		(assert-eq (cat ,name " memoize 1 return") 100 (. m :memoize 'c slow_gen))
		(assert-eq (cat ,name " memoize 1 find") 100 (. m :find 'c))
		(assert-eq (cat ,name " memoize 2 return") 100 (. m :memoize 'c slow_gen))
		(assert-eq (cat ,name " memoize count") 1 call_count)

		; each
		(defq keys (list) vals (list))
		(. m :each (lambda (k v) (push keys k) (push vals v)))
		(assert-eq (cat ,name " each count") 3 (length keys))

		; some, it stops at the first that is not :nil, and gives it
		(defq seen 0)
		(assert-true (cat ,name " some finds one") (find (. m :some (lambda (k v) (++ seen) k)) keys))
		(assert-eq (cat ,name " some stops there") 1 seen)
		(assert-eq (cat ,name " some of none") :nil (. m :some (lambda (k v) :nil)))

		; empty with a count, a part at a time, as good as ever meanwhile.
		; An emap's env is let go of as one
		(defq e (,constructor) steps 0)
		(each! (# (. e :insert (sym (str "k" (!))) (!))) '() 0 100)
		(cond
			((eql ,name "Emap")
				(assert-eq (cat ,name " empty part, all of it") :nil (. e :empty 30))
				(assert-eq (cat ,name " empty part, none left") 0 (. e :size)))
			(:t (assert-true (cat ,name " empty part, more") (. e :empty 30))
				(assert-true (cat ,name " empty part, fewer") (< (. e :size) 100))
				(. e :insert 'new 7)
				(assert-eq (cat ,name " empty part, then insert") 7 (. e :find 'new))
				(while (. e :empty 30) (++ steps))
				(assert-eq (cat ,name " empty part, till none") 0 (. e :size))
				(assert-true (cat ,name " empty part, in parts") (> steps 1))
				(assert-eq (cat ,name " empty part, of none") :nil (. e :empty 30))))

		; copy (shallow copy verification)
		(defq shallow_list (list 1 2))
		(defq shallow_arr (nums 10 20))
		(. m :insert 's_list shallow_list)
		(. m :insert 's_arr shallow_arr)
		(defq m2 (. m :copy))
		(assert-eq (cat ,name " copy find") 11 (. m2 :find 'a))
		(. m2 :insert 'a 99)
		(assert-eq (cat ,name " copy isolation") 11 (. m :find 'a))
		(assert-true (cat ,name " copy shallow list ref") (eql (weak-ref shallow_list) (weak-ref (. m2 :find 's_list))))
		(assert-true (cat ,name " copy shallow arr ref") (eql (weak-ref shallow_arr) (weak-ref (. m2 :find 's_arr))))

		; deep_copy verification
		(defq complex_val (list 1 2))
		(defq arr_val (nums 3 4))
		(. m :insert 'd complex_val)
		(. m :insert 'e arr_val)
		(defq m3 (. m :deep_copy))
		(defq found_val (. m3 :find 'd))
		(defq found_arr (. m3 :find 'e))
		(assert-true (cat ,name " deep_copy equal list") (equal? complex_val found_val))
		(assert-true (cat ,name " deep_copy list is independent") (nql (weak-ref complex_val) (weak-ref found_val)))
		(assert-true (cat ,name " deep_copy array is referenced") (eql (weak-ref arr_val) (weak-ref found_arr)))

		; empty? / empty
		(assert-true (cat ,name " not empty?") (not (. m :empty?)))
		(. m :empty)
		(assert-true (cat ,name " is empty?") (. m :empty?))

		; move
		(. m :insert 'x 500)
		(defq m4 (. m :move))
		(assert-eq (cat ,name " move find") 500 (. m4 :find 'x))
		(assert-true (cat ,name " move empty") (. m :empty?))

		; erase
		(. m4 :erase 'x)
		(assert-eq (cat ,name " erase") :nil (. m4 :find 'x))

		; resize
		(. m4 :insert 'y 600)
		(. m4 :resize 23)
		(assert-eq (cat ,name " resize find") 600 (. m4 :find 'y))))

(test-map-variety "Fmap" (# (Fmap 11)))
(test-map-variety "Emap" (# (Emap 11)))
(test-map-variety "Xmap" (# (Xmap 11)))
(test-map-variety "Lmap" (const Lmap))

(report-header "Custom Xmap")
; Custom case-insensitive string hash/cmp
(redefun my-hash (s) (hash (to-lower s)))
(redefun my-cmp (a b) (eql (to-lower a) (to-lower b)))

(defq cxm (Xmap 11 my-cmp my-hash))
(. cxm :insert "Hello" 123)
(assert-eq "custom Xmap find" 123 (. cxm :find "HELLO"))

(report-header "Map: Lmap & Fmap nil memoization")
(each (lambda (name constructor)
		(defq m (constructor))
		(defq nil_count 0)
		(defq nil_gen (lambda () (++ nil_count) :nil))
		(assert-eq (cat name " memoize nil return") :nil (. m :memoize 'd nil_gen))
		(assert-eq (cat name " memoize nil 2nd return") :nil (. m :memoize 'd nil_gen))
		(assert-eq (cat name " memoize nil count") 1 nil_count))
	'("Lmap" "Fmap") (list (const Lmap) (# (Fmap 11))))

;entries let go of by what they are, of each kind of map there is
(each (lambda (made name)
		(each (# (. made :insert %0 (* %0 10))) '(1 2 3 4 5 6))
		(assert-list-eq (cat name " :drop gives the keys that went") '(2 4 6) (sort (. made :drop (lambda (key &) (= (% key 2) 0))) (const -)))
		(assert-list-eq (cat name " and those stay that were not said") '(1 3 5) (sort (map (const first) (. made :tolist)) (const -)))
		(assert-list-eq (cat name " by the value of one") '(5) (. made :drop (lambda (& val) (= val 50))))
		(assert-list-eq (cat name " none if none is") '() (. made :drop (lambda (& val) (= val 50)))))
	(list (Fmap 11) (Lmap)) '("Fmap" "Lmap"))
