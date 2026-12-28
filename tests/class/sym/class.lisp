(report-header "Symbols: one object of a name, whoever makes it")

(assert-eq "one made of a str is the one the reader made" (weak-ref 'sc_one) (weak-ref (sym (cat "sc_" "one"))))
(assert-eq "and of a symbol, itself" (weak-ref 'sc_one) (weak-ref (sym 'sc_one)))
(assert-true "a str of the same name is another thing" (nql 'sc_one "sc_one"))
(assert-eq "though its characters are the same" 0 (cmp 'sc_one "sc_one"))
(assert-list-eq "names alike but for one character, its case or its length, are not one" '(0 1 2 3)
	(map (# (find %0 '(sc_two Sc_two sc_tw sc_two_))) (map (const sym) '("sc_two" "Sc_two" "sc_tw" "sc_two_"))))
;the table of them grows as they are made, and none is lost to that
(defq sc_names (map! (# (cat "sc_many_" (str (!)))) '() 0 2000) sc_syms (map (const sym) sc_names))
(assert-true "each of two thousand made again is the same" (every (# (eql (sym %0) %1)) sc_names sc_syms))
(assert-list-eq "a symbol is a str by its class" '(:seq :str :sym) (type-of 'sc_one))
(assert-list-eq "a part of one is a str, and no symbol" '("sc" :nil) (list (slice 'sc_one 0 2) (sym? (slice 'sc_one 0 2))))
