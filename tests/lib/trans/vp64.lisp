(report-header "To VP64: each op by the number the emulator has it by, and constants of each length")
(import "./trans_kit.inc")

;the ops in the order the emulator numbers them, src/host/vp64.cpp, X(name)
;of each, from the start of the list of them to the end of it
(defq vw_trans (tk-translator 'vp64 'VP64) vw_ops (list) vw_in :nil)
(lines! (lambda (line)
		(cond
			((found? line "#define VP64_OPS(X)") (setq vw_in :t) :nil)
			((not vw_in) :nil)
			((found? line "enum Opcodes") :t)
			(:t (each (# (if (starts-with "X" %0) (push vw_ops (second (split %0 (const (char-class "()"))))))) (split line (const (char-class " \t\\"))))
				:nil)))
	(file-stream "src/host/vp64.cpp"))
(assert-true "they are read" (> (length vw_ops) 150))

(defun vw-op (&rest inst)
	; (vw-op op operand ...) -> :nil | name
	;what the emulator has the first of its code as, the low 8 bits
	(if (defq native (tk-native vw_trans inst)) (elem-get vw_ops (logand (get-ushort native 0) 0xff))))
(defun vw-name (op) (join (split (str op) "-") "_"))
(each (lambda ((what operands ops))
		(assert-list-eq what (map (const vw-name) ops) (map (# (apply (const vw-op) (cat (list %0) operands))) ops)))
	'(("each of two registers" (:r1 :r2) (cpy-rr add-rr sub-rr mul-rr and-rr or-rr xor-rr shl-rr shr-rr asr-rr min-rr max-rr abs-rr swp-rr
			div-rr div-rr-u rem-rr rem-rr-u))
		("of two doubles" (:d1 :d2) (add-dd sub-dd mul-dd div-dd min-dd max-dd sqrt-dd abs-dd neg-dd cpy-dd))
		("of two singles" (:f1 :f2) (add-ff sub-ff mul-ff div-ff min-ff max-ff sqrt-ff abs-ff neg-ff))
		("between the kinds" (:d1 :r2) (cvt-dr cpy-dr))
		("and the other way" (:r1 :d2) (cvt-rd cpy-rd))
		("a load of each width" (:r1 8 :r2) (load-rcr load-rcr-b load-rcr-s load-rcr-i load-rcr-ub load-rcr-us load-rcr-ui lea-rcr))
		("by a register" (:r1 :r3 :r2) (load-rrr load-rrr-b load-rrr-s load-rrr-i load-rrr-ub load-rrr-us load-rrr-ui lea-rrr))
		("a store of each width" (:r1 :r2 8) (store-rrc store-rrc-b store-rrc-s store-rrc-i))
		("by a register too" (:r1 :r2 :r3) (store-rrr store-rrr-b store-rrr-s store-rrr-i))
		("those of a float" (:r1 8 :d2) (load-rcd load-rcf))
		("and out" (:d1 :r2 8) (store-drc store-frc))
		("a shift" (3 :r1) (shl-cr shr-cr asr-cr))
		("a return" () (ret))))
;the first of four forms is of 4 bits, the next of 20, 36 and 64, by how
;many units of 16 bits after it
(assert-list-eq "constants not of the form, or the length, said" '() (filter (lambda ((c form &ignore))
		(nql (str (list (vw-op 'cpy-cr c :r1) (length (tk-native vw_trans (list 'cpy-cr c :r1)))))
			(str (list (cat "cpy_cr_" (str form)) (* 2 (elem-get '(1 2 3 5) form))))))
	'((7 0) (-8 0) (8 1) (-9 1) (0x7ffff 1) (-0x80000 1) (0x80000 2) (0x7ffffffff 2) (-0x800000000 2) (0x800000000 3) (0x7fffffffffffffff 3))))
(assert-list-eq "what does nothing is nothing" '("" "" "" "" "" "")
	(map (# (tk-native vw_trans %0)) '((add-cr 0 :r1) (mul-cr 1 :r1) (and-cr -1 :r1) (or-cr 0 :r1) (cpy-rr :r1 :r1) (shl-cr 0 :r1))))
