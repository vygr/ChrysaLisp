(report-header "An error made: where it was, in which script and which frame")

(defun er-text (text)
	; (er-text text) -> the parts of the error a text run as a file gives
	(catch (repl (string-stream text) "er_name") (list %1 %2 %3 %4 %5 %6 %7)))

(assert-list-eq "a native's: its call, its name, what it was given, the file and the line"
	'("(pop array)" "wrong_types" (5) "er_name" 2)
	(progn (bind '(call name obj & file line &ignore) (er-text "1\n(pop 5)")) (list call name obj file line)))
(assert-list-eq "one thrown: its text, no name, its object" '("er" :nil "obj" "er_name" 1)
	(progn (bind '(call name obj & file line &ignore) (er-text "(throw {er} {obj})")) (list call name obj file line)))

;the frame is what *stack_frame* is where the error is made
(assert-list-eq "the frame" '(er_a er_b)
	(last (er-text "((lambda (*stack_frame*) (throw {er} 1)) '(er_a er_b))")))

;a form of any size may be its object, and is had whole, though of its text
;no more than 256 characters are said
(defq er_big (catch (throw "er big" (map! (const !) '() 0 1000)) (list %0 %3)))
(assert-eq "a large object, whole" 1000 (length (second er_big)))
(defq er_at (second (first (first (substr (first er_big) "Obj: ")))))
(assert-eq "its text cut short" 256 (- (length (first er_big)) er_at))
