(report-header "Errors: what one says of itself")

(defq ec_text (catch (throw "ec what" '(1 "a b" c)) %0))
(assert-true "what it was, first" (starts-with "Error: ec what " ec_text))
(assert-true "a native's has the name of what is wrong after it"
	(starts-with "Error: (first seq) not_a_sequence ! Repl: " (catch (first 5) %0)))
(assert-true "last its frame and its object, printed as in a list" (ends-with {Obj: (1 "a b" c)} ec_text))
(assert-true "with the frame before that" (found? ec_text " Frame: "))
(assert-true "the file of the test, and a line in it" (found? ec_text "tests/class/error/class.lisp("))
(assert-true "one with a str for its object" (ends-with {Obj: "a b"} (catch (throw "ec" "a b") %0)))
(assert-true "one with an empty text" (starts-with "Error:  " (catch (throw "" 1) %0)))
;one thrown again by who caught it is as the first said, in its text
(assert-true "one thrown with what another said" (found? (catch (catch (throw "ec in" 1) (throw %0 2)) %0) "ec in"))
