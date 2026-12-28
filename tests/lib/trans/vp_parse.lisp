(report-header "VP text: what the parser of it reads, and what it refuses")
(import "./trans_kit.inc")

;read by the translator to VP64, which every node has, and whose data is as
;it is written, so what was read is what comes out
(defq vt_trans (tk-translator 'vp64 'VP64))
(defun vt-reads (insts)
	; (vt-reads insts) -> :nil | hex
	(if (defq native (vt_trans (cat "(\qa/name\q\n(" insts "))"))) (hex-encode native)))
(each (lambda ((what insts want)) (assert-eq what (hex-encode want) (vt-reads insts))) (list
	(list "a number, and one below 0" "(byte 1 -1 0)" (cat (char 1) (char -1) (char 0)))
	(list "all 64 bits of one, at either end" "(long 9223372036854775807 -9223372036854775808)" (cat (char +max_long +long_size) (char +min_long +long_size)))
	(list "none at all" "" "")
	(list "white space between them, as much as there is" " \n(byte 1 2)\t\n\n (byte 3)\n" (cat (char 1) (char 2) (char 3)))
	(list "a string with brackets and a quote of the other kind" "(string \q(a) ;'b\q)" "(a) ;'b")
	(list "a label quoted, or not" "(string \qab\q) (label '_0) (label _1) (byte (- _0 *pc*) (- _1 *pc*))" (cat "ab" (char 0) (char 0)))
	(list "constants of the code alignment, 8 here" "(byte (calign 1 -1) (calign 2 0))" (cat (char 7) (char 16)))))
(assert-eq "what is after the instructions is let be" (hex-encode "x") (hex-encode (vt_trans "(\qa\q\n((string \qx\q))\n(more 1.5 {of} it))")))

(each (lambda ((what insts)) (assert-eq (cat "refused, " what) :nil (vt-reads insts))) '(
	("an op there is not" "(add-xx :r1 :r2)")
	("part of the name of one" "(byt 1)")
	("a label there is none of" "(jmp _4)")
	("a fixed" "(int 1.5)")
	("a form that is to be worked out" "(byte (+ 1 2))")
	("one of three places" "(label '_0) (byte (- _0 *pc* _0))")
	("a string with no end" "(string \qabc)")
	("a list in place of an op" "((byte 1))")))
(assert-list-eq "text cut short anywhere is refused, none reads past its end" '()
	(progn (defq vt_text "(\qa/name\q\n((label '_0)\n(add-cr -12 :r1)\n(string \qab\q)\n(byte (- _0 *pc*))))")
		(filter (# (vt_trans (slice vt_text 0 %0))) (map! (const !) '() 0 (- (length vt_text) 2)))))
(assert-true "all of it is read" (vt_trans vt_text))
