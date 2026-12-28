;the arrays of references and of numbers, what each function of theirs does
;with none, one and many, and as they grow. A list, a nums, a fixeds, a
;doubles and a path are each one. Slices, finds and joins of them are in the
;seq_ modules, raw kinds in bytes
(report-header "Arrays: made, filled, pushed, popped, cleared, set, sorted, and as they grow")

(import "lib/consts/numbers.inc")

;what a release binds in root.inc as elem-erase
(defq ta_erase (ffi "class/array/lisp_erase"))

(defq ta_makers (list (list "list" list '(1 2 3)) (list "nums" nums '(1 2 3))
	(list "fixeds" fixeds '(1.0 2.0 3.0)) (list "path" path '(1.0 2.0 3.0))
	(list "doubles" doubles (map (const n2d) '(1 2 3)))))

; --- the same of every kind ---

(each (lambda ((name maker elems))
		(defq a (apply maker (cat elems)) none (maker) x (first elems) z (third elems)
			say (# (cat name ": " %0)))
		(assert-list-eq (say "of three") elems a)
		(assert-eq (say "of none") 0 (length none))
		(assert-eq (say "pop of none") :nil (pop none))
		(assert-true (say "push gives it back") (eql a (push a x z)))
		(assert-list-eq (say "push of two") (cat elems (list x z)) a)
		(assert-eq (say "pop, the last") z (pop a))
		(assert-eq (say "pop, the one before") x (pop a))
		(assert-list-eq (say "and it is as it was") elems a)
		(assert-true (say "elem-set gives it back") (eql a (elem-set a 1 z)))
		(assert-list-eq (say "elem-set, the one and no other") (list x z z) a)
		(elem-set a -2 x)
		(assert-list-eq (say "elem-set from the end") (list x z x) a)
		(defq y (second elems))
		(each (lambda ((how erases))
				(defq e (maker x y z) say (# (cat name ", " how ": " %0)))
				(assert-true (say "elem-erase gives it back") (eql e (erases e 0)))
				(assert-list-eq (say "elem-erase, the last in its place") (list z y) e)
				(assert-true (say "elem-erase of a :nil index gives it back") (eql e (erases e (find x e))))
				(assert-list-eq (say "elem-erase of a :nil index takes nothing") (list z y) e)
				(assert-list-eq (say "elem-erase from the end") (list z) (erases e -2))
				(assert-eq (say "elem-erase, the only one") 0 (length (erases e 0))))
			(list (list "Lisp" elem-erase) (list "native" ta_erase)))
		(defq e (maker x y z x y z))
		(assert-true (say "elem-erase2 gives it back") (eql e (elem-erase2 e 0)))
		(assert-list-eq (say "elem-erase2, the last pair in its place") (list y z z x) e)
		(assert-true (say "elem-erase2 of a :nil index gives it back") (eql e (elem-erase2 e :nil)))
		(assert-list-eq (say "elem-erase2 of a :nil index takes nothing") (list y z z x) e)
		(assert-list-eq (say "elem-erase2, the last pair") (list y z) (elem-erase2 e 2))
		(assert-eq (say "elem-erase2, the only one") 0 (length (elem-erase2 e -3)))
		(assert-list-eq (say "clear from an index") (list x) (clear 1 a))
		(assert-eq (say "clear") 0 (length (clear a)))
		(push a z)
		(assert-list-eq (say "used again") (list z) a)
		;the room is not the length, and what is there is kept
		(assert-true (say "cap gives it back") (eql a (cap 100 a)))
		(assert-list-eq (say "cap keeps what is there") (list z) a)
		(assert-list-eq (say "fill, longer") (list x x x x) (fill a 4 x))
		(assert-list-eq (say "fill, shorter") (list z z) (fill a 2 z))
		(assert-eq (say "fill, none") 0 (length (fill a 0 z)))
		;past every size of room there is, each still in its place
		(times 1000 (push a x) (push a z))
		(assert-true (say "2000 pushed") (and (= (length a) 2000)
			(every (# (eql %0 (if (= (logand (!) 1) 0) x z))) a)))
		(times 1999 (pop a))
		(assert-list-eq (say "1999 popped") (list x) a)
		;a copy is another
		(defq b (cat a))
		(push b z)
		(assert-list-eq (say "a copy, pushed to, and what it is of") (list (list x) (list x z)) (list a b)))
	ta_makers)

; --- each is of its own class, and is told from the rest ---

(assert-list-eq "the class of each" '(:nums :fixeds :path :doubles :list)
	(map (# (last (type-of %0))) (list (nums 1) (fixeds 1.0) (path 1.0) (doubles +double_1) (list 1))))
(test-cases
	(eql (nums 1 2) (nums 1 2)) :t
	(eql (nums 1 2) (nums 1 3)) :nil
	(eql (nums 1 2) (nums 1 2 3)) :nil
	(eql (nums) (nums)) :t
	(eql (nums 1) (fixeds (>> 1.0 16))) :nil
	(eql (fixeds 1.0) (path 1.0)) :nil)

; --- a list holds references: an element is let go of, or kept ---

(defq ta_in (list "kept") ta_list (list ta_in ta_in))
(elem-set ta_list 0 1)
(assert-true "elem-set lets one go, not the other" (eql ta_in (second ta_list)))
(assert-list-eq "elem-erase of a number, what is held is kept" (list ta_in) (ta_erase ta_list 0))
(ta_erase (push ta_list ta_in) 0)
(assert-true "elem-erase of one of two references" (and (= (length ta_list) 1) (eql ta_in (first ta_list))))
(clear ta_list)
(assert-list-eq "clear, and what was held elsewhere is whole" '("kept") ta_in)
(defq ta_list (fill (list) 3 ta_in))
(push (first ta_list) 2)
(assert-list-eq "a fill is the one, three times" '(("kept" 2) ("kept" 2) ("kept" 2)) ta_list)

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
	(sort (list 2 1) (const -)) '(1 2)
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
(assert-error "elem-set of none" (elem-set (list) 0 0) {(elem-set array idx elem) not_valid_index})
(defq ta_pairs (elem-erase2 (list ta_in "a" ta_in ta_in) 0))
(assert-true "elem-erase2 lets go of two, what is held is whole" (and (= (length ta_pairs) 2) (every (# (eql ta_in %0)) ta_pairs)))
(assert-error "elem-erase2 past the end" (elem-erase2 (list 1 2) 2) {(elem-erase2 array idx) not_valid_index})
(assert-error "elem-erase2 of the end of one and the start of another" (elem-erase2 (list 1 2 3 4) 1) {(elem-erase2 array idx) not_valid_index})
(assert-error "elem-erase2 of one" (elem-erase2 (list 1) 0) {(elem-erase2 array idx) not_valid_index})
(assert-list-eq "elem-erase of a :nil index many times, what is held is whole" (list ta_in)
	(progn (times 100 (ta_erase ta_list :nil) (elem-erase2 ta_list :nil)) (slice ta_list 0 1)))
(assert-error "elem-erase2 by a symbol" (elem-erase2 (list 1 2) :t) {(elem-erase2 array idx) wrong_types})
(assert-error "elem-erase2 of a string" (elem-erase2 "abcd" 0) {(elem-erase2 array idx) wrong_types})
(assert-error "elem-erase past the end" (ta_erase (list 1 2) 2) {(elem-erase array idx) not_valid_index})
(assert-error "elem-erase before the start" (ta_erase (list 1 2) -4) {(elem-erase array idx) not_valid_index})
(assert-error "elem-erase of none" (ta_erase (list) 0) {(elem-erase array idx) not_valid_index})
(assert-error "elem-erase of a string" (ta_erase "ab" 0) {(elem-erase array idx) wrong_types})
(assert-error "elem-erase at a fixed" (ta_erase (list 1 2) 1.0) {(elem-erase array idx) wrong_types})
(assert-error "elem-set of a string" (elem-set "ab" 0 "c") {(elem-set array idx elem) wrong_types})
(assert-error "fill by a fixed length" (fill (list) 1.0 0) {(fill array length value) wrong_types})

; --- a trap: (apply list x) is x, not another ---

(defq ta_same (list 1 2))
(assert-true "apply hands list its arguments, and it gives them back" (eql ta_same (apply (const list) ta_same)))
