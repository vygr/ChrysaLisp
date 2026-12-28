(report-header "Functions: a native as a value")

(assert-list-eq "its class, which is not one of numbers" '(:func) (type-of first))
(assert-list-eq "a native is a function, a lambda is a list" '(:t :nil :nil) (map (# (if (func? %0) :t)) (list first (lambda ()) 'first)))
(assert-eq "printed by its own name, whatever it is bound to" "#length" (progn (defq fc_named length) (str fc_named)))
(assert-list-eq "it is itself, and not another" '(:t :nil) (list (eql first first) (eql first second)))
(assert-eq "so it is found in a list" 1 (find last (list first last rest)))
(assert-list-eq "one given to who calls it" '(1 3) (map first '((1 2) (3 4)))) ;check off, that it can be is what is tried
