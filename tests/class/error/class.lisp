(report-header "Errors: what one says of itself")

(defq ec_text (catch (throw "ec what" '(1 "a b" c)) %0))
(assert-true "a native's has the name of what is wrong after what it was"
	(starts-with "Error: (first seq) not_a_sequence ! Repl: " (catch (first 5) %0)))
(assert-list-eq "what it was first, the file and a line in it, its frame, and its object last, printed as in a list" '(:t :t :t :t)
	(map (# (if %0 :t :nil)) (list (starts-with "Error: ec what " ec_text) (found? ec_text "tests/class/error/class.lisp(")
		(found? ec_text " Frame: ") (ends-with {Obj: (1 "a b" c)} ec_text))))
(assert-true "one with a str for its object" (ends-with {Obj: "a b"} (catch (throw "ec" "a b") %0)))
(assert-true "one with an empty text" (starts-with "Error:  " (catch (throw "" 1) %0)))
;one thrown again by who caught it is as the first said, in its text
(assert-true "one thrown with what another said" (found? (catch (catch (throw "ec in" 1) (throw %0 2)) %0) "ec in"))
