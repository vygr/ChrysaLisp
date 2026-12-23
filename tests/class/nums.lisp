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
		(list "doubles" doubles (const n2d)) (list "floats" floats (const n2f)))
	tn_two (list (list "add" nums-add +) (list "sub" nums-sub -) (list "mul" nums-mul *)
		(list "div" nums-div /) (list "mod" nums-mod %) (list "min" nums-min min) (list "max" nums-max max)))

(defun tn-make (maker to vals n)
	; (tn-make maker to vals n) -> vector
	;the first n of vals, as numbers of a kind. A nums is of integers, so
	;they are made four times as big first, and none is lost
	(apply maker (map! (# (if (eql maker nums) (n2i (* %0 4.0)) (if (fixeds?? (maker)) %0 (to %0)))) (list vals) 0 n)))

(defun tn-same (a b)
	; (tn-same a b) -> :t | :nil
	;the same numbers to the bit, and as many
	(and (= (length a) (length b)) (every (const eql) a b)))

(each (lambda ((name maker to))
		(each (lambda ((op vec_op op1))
				;the mod of a fixeds is not the % of a fixed where a sign is
				;under 0, -3.25 of 5.5 is 2.25 and not -3.25, so there of none
				(defq bad (list) sign (if (and (eql op "mod") (eql name "fixeds")) abs (# %0)))
				(each! (lambda ()
						(defq n (!) a (tn-make maker to (map sign tn_a) n) b (tn-make maker to (map sign tn_b) n)
							a_was (cat a) b_was (cat b) out (tn-make maker to tn_b n) want (map op1 a b)
							got (vec_op a b))
						(unless (and (tn-same want got) (tn-same a a_was) (tn-same b b_was)
								;to an out, that is given back, and to the first itself
								(eql out (vec_op a b out)) (tn-same want out)
								(eql a (vec_op a b a)) (tn-same want a))
							(push bad (list n want got)))) '() 1 10)
				(assert-list-eq (cat "nums-" op " of " name) '() bad)) tn_two)
		(defq bad (list))
		(each! (lambda ()
				(defq n (!) a (tn-make maker to tn_a n) b (tn-make maker to tn_b n)
					k (last (tn-make maker to '(-2.5) 1)) all (reduce + a)
					scaled (map (# (* %0 k)) a) added (map (# (+ %0 (* %1 k))) a b) out (cat b) out1 (cat b))
				(unless (tn-same (map abs a) (nums-abs a)) (push bad (list "abs" n)))
				(unless (eql all (nums-sum a)) (push bad (list "sum" n all (nums-sum a))))
				(unless (and (tn-same scaled (nums-scale a k)) (eql out (nums-scale a k out)) (tn-same scaled out))
					(push bad (list "scale" n scaled (nums-scale a k))))
				(unless (and (tn-same added (nums-add-scaled a b k)) (eql out1 (nums-add-scaled a b k out1))
						(tn-same added out1))
					(push bad (list "add-scaled" n added (nums-add-scaled a b k))))
				(unless (eql (reduce + (map * a b)) (nums-dot a b))
					(push bad (list "dot" n (reduce + (map * a b)) (nums-dot a b))))) '() 1 10)
		(assert-list-eq (cat "abs, sum, scale, add-scaled and dot of " name) '() bad))
	tn_kinds)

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
