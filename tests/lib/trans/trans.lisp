(report-header "The translators, what each has the same: data, padding, and labels where they come to be")
(import "./trans_kit.inc")

(each (lambda ((cpu abi))
		(defq trans (tk-translator cpu abi) name (cat (str cpu) " " (str abi) ": ") al (code-align cpu)
			gives (lambda (what want &rest insts) (assert-eq (cat name what) (if want (hex-encode want)) (if (defq got (apply (const tk-native) (cat (list trans) insts))) (hex-encode got)))))
		(gives "each width of number, the low byte first" (cat (char 0x11) (char 0x3322 +short_size) (char 0x77665544 +int_size) (char -2 +long_size) (char 7) (char -1))
			'(byte 0x11) '(short 0x3322) '(int 0x77665544) '(long -2) '(byte 7 -1))
		(gives "a string as it is, no more" (cat "ab \q" (char 0)) (list 'string "ab \q") '(byte 0))
		(gives "padded, with a fill if one is said, and not if it is there" (cat "a" (char 0 3) "bcde" "f" (char 0x5a5a5a 3))
			'(string "a") '(align 4) '(string "bcde") '(align 4) '(string "f") '(align 4 0x5a))
		(gives "to its CPU's code alignment" (cat "a" (apply (const cat) (map! (lambda () (char 0)) '() 1 al)) "b") '(string "a") '(calign) '(string "b"))
		(gives "a trash and a nop are none" "ab" '(string "a") '(trash :r1) '(nop) '(string "b"))
		;0 is a label at the start, 2 one at 6, the bytes said by hand
		(gives "a label from where it is, and one from another, either way" (cat "ab" (char -2) (char 3) (char 6) (char -6) "z")
			'(label '_0) '(string "ab") '(byte (- _0 *pc*)) '(byte (- *pc* _0)) '(byte (- _2 _0)) '(byte (- _0 _2)) '(label '_2) '(string "z"))
		;a branch over more and less than each form of it reaches, on and back:
		;the label is where the text after it is, for all that grew before it
		(each (lambda (far)
				(defq native (tk-native trans (list 'long (list '- '_3 '_0)) '(label '_0) '(beq-rr :r1 :r2 _3) '(string "pad") (list 'align far)
						'(jmp _0) '(blt-dd :d1 :d2 _0) '(label '_3) '(string "MARK") '(align 8)))
				(assert-eq (cat name "the mark after branches of " (str far) " is where the label is") "MARK"
					(if native (slice native (+ 8 (get-long native 0)) (+ 12 (get-long native 0))))))
			'(16 256 8192 65536))
		(assert-eq (cat name "a label that is none is refused") :nil (tk-native trans '(jmp _7)))
		(assert-eq (cat name "nothing is nothing") "" (tk-native trans))) +tk_platforms)
