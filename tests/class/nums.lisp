;the maths of the number vectors, a nums, a fixeds, a doubles and a floats,
;each function held to the plain one on each element, at every length to 9:
;the native code does them some at a time, and what is left over by a way of
;its own
(report-header "Number vectors: each function as the plain one is, at every length to 9")

(import "lib/consts/numbers.inc")

;numbers with a sign, a fraction where there can be one, none the same, and
;none of the second 0, to divide by
(defq tn_a '(7.5 -3.25 0.0 12.0 -8.5 1.25 100.0 -0.5 6.0) tn_b '(2.0 5.5 -1.25 -4.0 3.0 0.5 -7.0 9.0 -6.0)
	tn_kinds (list (list "nums" nums (const n2i)) (list "fixeds" fixeds :nil)
		(list "doubles" doubles (const n2d)) (list "floats" floats (const n2f))))

(defun tn-make (maker to vals n)
	; (tn-make maker to vals n) -> vector
	;the first n of vals, as numbers of a kind. A nums is of integers, so
	;they are made four times as big first, and none is lost
	(apply maker (map! (# (if (eql maker nums) (n2i (* %0 4.0)) (if (fixeds?? (maker)) %0 (to %0)))) (list vals) 0 n)))

(defun tn-same (a b)
	; (tn-same a b) -> :t | :nil
	;the same numbers to the bit, and as many
	(and (= (length a) (length b)) (every (const eql) a b)))

(defun tn-two (vec_op op maker to)
	; (tn-two vec_op op maker to) -> ((n want got) ...)
	;where a function of two is not the plain one on each element, at every
	;length, to a new vector, to an out, that is given back, and to its own
	;first, what it is given else left as it was
	(defq bad (list))
	(each! (lambda ()
			(defq n (!) a (tn-make maker to tn_a n) b (tn-make maker to tn_b n)
				a_was (cat a) b_was (cat b) out (tn-make maker to tn_b n) want (map op a b)
				got (vec_op a b))
			(unless (and (tn-same want got) (tn-same a a_was) (tn-same b b_was)
					(eql out (vec_op a b out)) (tn-same want out)
					(eql a (vec_op a b a)) (tn-same want a))
				(push bad (list n want got)))) '() 1 10)
	bad)

(defun tn-by (vec_op op maker to)
	; (tn-by vec_op op maker to) -> ((n want got) ...)
	;the same, of (vec_op a b k [out]) and an (op a b k) of each element
	(defq bad (list) k (last (tn-make maker to '(-2.5) 1)))
	(each! (lambda ()
			(defq n (!) a (tn-make maker to tn_a n) b (tn-make maker to tn_b n) out (cat b)
				want (map (# (op %0 %1 k)) a b) got (vec_op a b k))
			(unless (and (tn-same want got) (eql out (vec_op a b k out)) (tn-same want out))
				(push bad (list n want got)))) '() 1 10)
	bad)

(defun tn-one (vec_op op maker to)
	; (tn-one vec_op op maker to) -> ((n want got) ...)
	;the same, of what gives one number of a vector, or of two
	(defq bad (list))
	(each! (lambda ()
			(defq n (!) a (tn-make maker to tn_a n) b (tn-make maker to tn_b n)
				want (op a b) got (vec_op a b))
			(unless (eql want got) (push bad (list n want got)))) '() 1 10)
	bad)

(each (lambda ((name maker to))
		(defq say (# (cat %0 " of " name)))
		(assert-list-eq (say "nums-add") '() (tn-two nums-add + maker to))
		(assert-list-eq (say "nums-sub") '() (tn-two nums-sub - maker to))
		(assert-list-eq (say "nums-mul") '() (tn-two nums-mul * maker to))
		(assert-list-eq (say "nums-div") '() (tn-two nums-div / maker to))
		(assert-list-eq (say "nums-mod") '() (tn-two nums-mod % maker to))
		(assert-list-eq (say "nums-min") '() (tn-two nums-min min maker to))
		(assert-list-eq (say "nums-max") '() (tn-two nums-max max maker to))
		(assert-list-eq (say "nums-abs") '()
			(tn-two (lambda (a & &optional out) (if out (nums-abs a out) (nums-abs a))) (lambda (x &) (abs x)) maker to))
		(assert-list-eq (say "nums-scale") '()
			(tn-by (lambda (a & k &optional out) (if out (nums-scale a k out) (nums-scale a k))) (lambda (x & k) (* x k)) maker to))
		(assert-list-eq (say "nums-add-scaled") '() (tn-by nums-add-scaled (lambda (x y k) (+ x (* y k))) maker to))
		(assert-list-eq (say "nums-sum") '() (tn-one (lambda (a &) (nums-sum a)) (lambda (a &) (reduce + a)) maker to))
		(assert-list-eq (say "nums-dot") '() (tn-one nums-dot (lambda (a b) (reduce + (map * a b))) maker to)))
	tn_kinds)

(assert-list-eq "the mod of a fixeds goes with what is divided, as % does" (list (% -3.25 5.5) (% 3.25 -5.5))
	(nums-mod (fixeds -3.25 3.25) (fixeds 5.5 -5.5)))

; --- from one kind to another ---

(test-cases
	(nums-convert (fixeds 1.5 -1.5 0.25) (nums)) '(1 -2 0)
	(nums-convert (nums 1 -2 3) (fixeds)) '(1.0 -2.0 3.0)
	(nums-convert (nums-convert (fixeds 1.5 -1.5 0.25) (doubles)) (fixeds)) '(1.5 -1.5 0.25)
	(nums-convert (nums-convert (fixeds 1.5 -1.5 0.25) (floats)) (fixeds)) '(1.5 -1.5 0.25)
	(nums-convert (nums) (doubles)) '())
(defq tn_out (nums 9 9 9 9 9))
(assert-true "to one that is longer, which is given back" (eql tn_out (nums-convert (fixeds 4.0 5.0) tn_out)))
(assert-list-eq "and is made as long as what it is of" '(4 5) tn_out)

; --- what they do not take ---

(assert-error "a shorter second" (nums-add (nums 1 2) (nums 1)) {(nums-add nums nums [nums])})
(assert-error "two kinds" (nums-add (nums 1) (fixeds 1.0)) {(nums-add nums nums [nums])})
(assert-error "a shorter out" (nums-mul (nums 1 2) (nums 1 2) (nums 1)) {(nums-mul nums nums [nums])})
(assert-error "a list" (nums-sub (list 1) (list 1)) {(nums-sub nums nums [nums])})
(assert-error "the sum of none" (nums-sum (nums)) {(nums-sum nums) wrong_types})
(assert-error "a scale of another kind's out" (nums-scale (nums 1) 2 (fixeds 1.0)) {(nums-scale nums scale [nums]) wrong_types})
(assert-error "the dot of two lengths" (nums-dot (nums 1 2) (nums 1)) {(nums-dot nums nums) wrong_types})
(assert-error "add-scaled, a shorter second" (nums-add-scaled (nums 1 2) (nums 1) 2) {(nums-add-scaled nums nums scale [nums]) wrong_types})
