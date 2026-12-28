(report-header "Sym and gensym: what they take, and that a gensym is new")

(assert-eq "one of any characters" "a b)" (cat "" (sym "a b)")))
(assert-eq "of none" 0 (length (sym "")))
(assert-error "of nothing" (sym) {(sym str) wrong_num_of_args})
(assert-error "of two" (sym "a" "b") {(sym str) wrong_num_of_args})
(assert-error "of a num" (sym 1) {(sym str) not_a_string})
(assert-error "of a list of strs" (sym '("a")) {(sym str) not_a_string})

(defq sl_many (map! (const gensym) '() 0 200))
(assert-true "each gensym is a symbol" (every (const sym?) sl_many))
(assert-eq "and none is another" 200 (length (reduce (# (if (find %1 %0) %0 (push %0 %1))) sl_many (list))))
(assert-error "a gensym takes nothing" (gensym 1) {(gensym) wrong_num_of_args})
