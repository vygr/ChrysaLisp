;the arrays of references and of numbers, what each function of theirs does
;with none, one and many, and as they grow. A list, a nums, a fixeds, a
;doubles and a path are each one. Slices, finds and joins of them are in the
;seq_ modules, raw kinds in bytes
(report-header "Arrays: made, filled, pushed, popped, cleared, set, sorted, and as they grow")


;what a release binds in root.inc as elem-erase
(defq ta_erase (ffi "class/array/lisp_erase"))

(defq ta_makers (list (list "list" list '(1 2 3)) (list "nums" nums '(1 2 3))
	(list "fixeds" fixeds '(1.0 2.0 3.0)) (list "path" path '(1.0 2.0 3.0))
	(list "doubles" doubles '(1d 2d 3d))))

; --- the same of every kind ---

(each (lambda ((name maker elems))
		(defq a (apply maker (cat elems)) x (first elems) z (third elems)
			say (# (cat name ": " %0)))
		(assert-list-eq (say "of three") elems a)
		(push a x z)
		(assert-list-eq (say "popped, and what is left") (list z x elems) (list (pop a) (pop a) a)))
	ta_makers)

; --- references and raw numbers: the other kinds have no storage of their own ---

(each! (lambda ((name maker elems))
		(defq a (apply maker (cat elems)) x (first elems) y (second elems) z (third elems)
			say (# (cat name ": " %0)))
		(push a x z)
		(assert-list-eq (say "push of two") (cat elems (list x z)) a)
		(elem-set (elem-set a 1 z) -2 x)
		(assert-list-eq (say "elem-set, and from the end") (list x z z x x) a)
		(each (lambda ((how erases))
				(defq e (maker x y z))
				(assert-list-eq (cat name ", " how ": elem-erase, the last in its place, then of a :nil index and the end")
					(list (list z y) (list z))
					(list (cat (erases e 0)) (erases (erases e :nil) -2))))
			(list (list "Lisp" elem-erase) (list "native" ta_erase)))
		(defq e (maker x y z x y z))
		(assert-list-eq (say "elem-erase2, the last pair in its place, then of a :nil index and the end")
			(list (list y z z x) (list y z))
			(list (cat (elem-erase2 e 0)) (elem-erase2 (elem-erase2 e :nil) -3)))
		;the room is not the length, and what is there is kept
		(assert-list-eq (say "clear, used again, and cap") (list z) (cap 100 (push (clear a) z)))
		(assert-list-eq (say "fill, longer, shorter and none") (list (list x x x x) (list z z) (list))
			(list (cat (fill a 4 x)) (cat (fill a 2 z)) (progn (fill a 0 z) a)))
		;past every size of room there is, each still in its place
		(times 1000 (push a x) (push a z))
		(assert-true (say "2000 pushed") (and (= (length a) 2000)
			(every (# (eql %0 (if (= (logand (!) 1) 0) x z))) a)))
		;a copy is another
		(defq a (maker x) b (cat a))
		(push b z)
		(assert-list-eq (say "a copy, pushed to, and what it is of") (list (list x) (list x z)) (list a b)))
	(list ta_makers) 0 2)

; --- each is of its own class, and is told from the rest ---

(assert-list-eq "the class of each" '(:nums :fixeds :path :doubles :list)
	(map (# (last (type-of %0))) (list (nums 1) (fixeds 1.0) (path 1.0) (doubles 1d) (list 1))))
(test-cases
	(eql (nums 1 2) (nums 1 3)) :nil
	(eql (nums 1 2) (nums 1 2 3)) :nil
	(eql (nums) (nums)) :t
	(eql (nums 1) (fixeds (>> 1.0 16))) :nil
	(eql (fixeds 1.0) (path 1.0)) :nil)

; --- a list holds references: an element is let go of, or kept ---

(defq ta_in (list "kept") ta_list (list ta_in ta_in))
(elem-set ta_list 0 1)
(assert-true "elem-set lets one go, not the other" (eql ta_in (second ta_list)))
(ta_erase (ta_erase (push ta_list ta_in) 0) 0)
(assert-true "elem-erase of one of two references" (and (= (length ta_list) 1) (eql ta_in (first ta_list))))
(defq ta_list (fill (list) 3 ta_in))
(push (first ta_list) 2)
(assert-list-eq "a fill is the one, three times" '(("kept" 2) ("kept" 2) ("kept" 2)) ta_list)
(assert-list-eq "a list filled with what it holds" '((1) (1) (1))
	(let ((l (list (list 1)))) (fill l 3 (first l))))
(assert-eq "a long fill, all of it" -300000 (nums-sum (fill (nums) 100000 -3)))

; --- in order ---

(defun ta-shuffled (n)
	; (ta-shuffled n) -> list
	;0 to n less 1, each the once, in no order: steps of 7 round a prime
	(defq out (list) at 0)
	(times n (push out (setq at (% (+ at 7) n))))
	out)
(defq ta_sorted (sort (ta-shuffled 997) (const -)))
(assert-true "997 in order" (every (# (= %0 (!))) ta_sorted))
(assert-true "in order already, and the wrong way round" (and
	(every (# (= %0 (!))) (sort (cat ta_sorted) (const -)))
	(every (# (= %0 (- 996 (!)))) (sort (cat ta_sorted) (# (- %1 %0))))))
(test-cases
	(sort (list) (const -)) '()
	(sort (list 1) (const -)) '(1)
	(sort (list 3 1 3 1 3) (const -)) '(1 1 3 3 3)
	(sort (list "b" "a" "" "ab")) '("" "a" "ab" "b"))

; --- what each does not take ---

;check off, two kinds are what is tested
(assert-error "nums of two kinds" (nums 1 1.0) {(nums [num ...]) wrong_types})
;check off, the same
(assert-error "fixeds of two kinds" (fixeds 1.0 1) {(fixeds [fixed ...]) wrong_types})
(assert-error "doubles of a string" (doubles "1") {(doubles [double ...]) wrong_types})
(assert-error "path of a list" (path (list 1.0)) {(path [fixed ...]) wrong_types})
(assert-error "sort of a nums" (sort (nums 2 1)) {(sort list [fcmp start end]) wrong_types})
(assert-error "pop of a string" (pop "abc") {(pop array) wrong_types})
(assert-error "push to a string" (push "abc" "d") {(push array elem ...) wrong_types})
(assert-error "clear of a num" (clear 1) {(clear [idx] array ...) wrong_types})
(assert-error "cap of a string" (cap 1 "abc") {(cap len array ...) wrong_types})
(assert-error "elem-set past the end" (elem-set (list 1 2) 2 0) {(elem-set array idx elem) not_valid_index})
(assert-error "elem-set before the start" (elem-set (list 1 2) -4 0) {(elem-set array idx elem) not_valid_index})
(defq ta_pairs (elem-erase2 (list ta_in "a" ta_in ta_in) 0))
(assert-true "elem-erase2 lets go of two, what is held is whole" (and (= (length ta_pairs) 2) (every (# (eql ta_in %0)) ta_pairs)))
(assert-error "elem-erase2 past the end" (elem-erase2 (list 1 2) 2) {(elem-erase2 array idx) not_valid_index})
(assert-error "elem-erase2 of the end of one and the start of another" (elem-erase2 (list 1 2 3 4) 1) {(elem-erase2 array idx) not_valid_index})
(assert-list-eq "elem-erase of a :nil index many times, what is held is whole" (list ta_in)
	(progn (times 100 (ta_erase ta_list :nil) (elem-erase2 ta_list :nil)) (slice ta_list 0 1)))
(assert-error "elem-erase2 by a symbol" (elem-erase2 (list 1 2) :t) {(elem-erase2 array idx) wrong_types})
(assert-error "elem-erase2 of a string" (elem-erase2 "abcd" 0) {(elem-erase2 array idx) wrong_types})
(assert-error "elem-erase past the end" (ta_erase (list 1 2) 2) {(elem-erase array idx) not_valid_index})
(assert-error "elem-erase before the start" (ta_erase (list 1 2) -4) {(elem-erase array idx) not_valid_index})
(assert-error "elem-erase of a string" (ta_erase "ab" 0) {(elem-erase array idx) wrong_types})
(assert-error "elem-erase at a fixed" (ta_erase (list 1 2) 1.0) {(elem-erase array idx) wrong_types})
(assert-error "elem-set of a string" (elem-set "ab" 0 "c") {(elem-set array idx elem) wrong_types})
(assert-error "fill by a fixed length" (fill (list) 1.0 0) {(fill array length value) wrong_types})
(assert-error "fill below none" (fill (list 1 2) -1 0) {(fill array length value) wrong_types})
;not a map or a set, their elements are their own
(assert-error "fill of an env" (fill (env 1) 2 1) {(fill array length value) wrong_types})
(assert-list-eq "cap below none is no less room" '(1 2) (cap -1 (list 1 2)))

;the hash of a vector of numbers is of what is in it, in its order, and of how many: three of 0 to 7 each way, and none to
;eight of 0, each have one of their own, and two alike the same. Of small doubles and floats the low bits are all 0
(defun array-hashed (maker to)
	; (array-hashed maker lambda) -> num
	;how many hashes there are of them all
	(defq seen (Fset 101) zero (to 0))
	(times 512
		(defq i (!) v (maker (to (>> i 6)) (to (logand (>> i 3) 7)) (to (logand i 7))))
		(unless (= (hash v) (hash (cat v))) (throw "Two that are alike hash apart !" v))
		(. seen :insert (hash v)))
	(times 9 (if (/= (!) 3) (. seen :insert (hash (fill (maker) (!) zero)))))
	(defq many 0)
	(. seen :each (# (++ many) %0))
	many)
(assert-list-eq "each vector of numbers a hash of its own" '(520 520 520 520 520 520 520)
	(map array-hashed (list nums fixeds doubles floats ints shorts bytes) (list n2i n2q n2d n2f n2i n2i n2i)))
