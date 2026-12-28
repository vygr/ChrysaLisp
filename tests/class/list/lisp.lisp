(report-header "Merge, pivot, sort, copy: what each refuses")

(assert-error "a copy of nothing" (copy) {(copy form) wrong_num_of_args})
(assert-error "of two" (copy 1 2) {(copy form) wrong_num_of_args})
(assert-eq "of what is no list, itself" "a" (copy "a"))

;merge puts on the first what of the second it has not, each the once
(defq ll_to (list 1 'a))
(assert-eq "it gives the list it added to" (weak-ref ll_to) (weak-ref (merge ll_to '(a b 1 b c))))
(assert-list-eq "in the order they came" '(1 a b c) ll_to)
(assert-list-eq "of none, and onto none" '((1) (1)) (list (merge (list 1) '()) (merge (list) '(1))))
(assert-error "of one" (merge (list 1)) {(merge dlist slist) wrong_types})
(assert-error "onto a str" (merge "a" '("b")) {(merge dlist slist) wrong_types})

(assert-error "sorted, a str" (sort "cba") {(sort list [fcmp start end]) wrong_types})
