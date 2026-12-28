(report-header "Ffi: a native function by its path, bound to a name, or not")

(defq fi_length (ffi "class/seq/lisp_length"))
(assert-true "with a path alone it gives the function" (func? fi_length))
(assert-eq "which is called as any other" 3 (fi_length "abc"))
(assert-eq "and is the one a name of root.inc has" (str length) (str fi_length))
(assert-eq "the path may be worked out" 2 ((ffi (cat "class/seq/" "lisp_length")) '(1 2)))

(assert-true "with a name it gives it as well" (func? (ffi "class/seq/lisp_first" fi_first)))
(assert-eq "and binds it" "a" (fi_first "abc"))
((lambda () (ffi "class/seq/lisp_last" fi_last)))
(assert-eq "where it is, here in a lambda, and not outside" :nil (get 'fi_last))

;a function of flags is given its form as it is written, nothing evaluated
(ffi "class/lisp/lisp_quote" fi_quote 1)
(assert-eq "one given its args raw" 3 (length (fi_quote (+ 1 2))))
(ffi "class/lisp/lisp_identity" fi_identity 0)
(assert-eq "one given their values" 3 (fi_identity (+ 1 2)))

(defq fi_said {(ffi path [sym flags]) wrong_types})
(assert-error "a path there is no function at" (ffi "class/seq/lisp_no_such") fi_said)
(assert-error "a path that is no str" (ffi 5) fi_said)
(assert-error "a name that is no symbol" (ffi "class/seq/lisp_length" "fi_length") fi_said)
(assert-error "flags that are no num" (ffi "class/seq/lisp_length" fi_flags "1") fi_said)
(assert-eq "and nothing is bound" :nil (get 'fi_flags))
(assert-error "an error of the path is the error" (ffi (throw "fi path" 1)) {fi path})
