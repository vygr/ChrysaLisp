(report-header "A VP function made as a program runs")

(import "lib/asm/jit.inc")

;a name of this run's own
(defq ji_name (cat "tests/jit_" (str (pii-pid))) ji_file (cat (load-path) ji_name)
	ji_text (cat "(include \qlib/asm/func.inc\q)\n(include \qclass/num/class.inc\q)\n(include \qclass/lisp/class.inc\q)\n(def-func '" ji_name ")\n"
		"(entry '(:r0 :r1))\n(vp-push :r0)\n(call :num :create '(42) '(:r1))\n(vp-pop :r0)\n(exit '(:r0 :r1))\n(vp-ret)\n(def-func-end)\n"))

(assert-eq "made and called" 42 ((jit-native ji_name ji_text)))
;one kept is bound and its text not looked at
(assert-eq "found again" 42 ((jit-native ji_name "not VP")))

(each (const pii-remove) (list ji_file (cat ji_file ".vp")))
