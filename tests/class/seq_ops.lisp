;assures class/array
(report-header "Sequence Ops: lengths, rest and most, lmatch?, copy of maps and sets, slices")

; --- Length Utils ---
(defq l_seqs (list "a" "abc" "ab"))
(assert-eq "max-length" 3 (max-length l_seqs))
(assert-eq "min-length" 1 (min-length l_seqs))
(assert-eq "min-length empty" 0 (min-length (list)))

; lmatch? matches a list against a pattern list
(assert-true "an & of the pattern matches anything" (lmatch? '(1 2 3 4 3) '(1 & 3 & 3)))
(assert-true "and a _ is only itself" (not (lmatch? '(1 2 3 4 3) '(1 _ 3 4 3))))

; --- copy, of what tests/class/lisp/root_traps does not: a pmap and a pset in a list ---
; Lists are deep-copied for nested :list types, but reference :pmap, :pset, :array and other types
(defq inner_list (list 1 2))
(defq inner_pmap (pmap 'a 10))
(defq list_copy (copy (list inner_list inner_pmap)))

(assert-true "nested pmap in copy is referenced" (eql (weak-ref inner_pmap) (weak-ref (second list_copy))))

; --- slices ---
(assert-list-eq "slices empty" (list) (slices '()))
(assert-list-eq "slices non-contiguous" (list (list 1 4) (list 5 7) (list 9 10)) (slices '(1 2 3 5 6 9)))
(assert-list-eq "slices unsorted input" (list (list 1 4) (list 6 8)) (slices '(3 2 1 6 7)))
