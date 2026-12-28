(report-header "To la64: instructions as the LoongArch manual has them")
(import "./trans_kit.inc")

;:r0 is a0, r4, and :r1 a1, worked by hand from the formats of the
;LoongArch Reference Manual, volume 1: an op, then rk or a constant from bit
;10, rj from 5, rd from 0
(defq tl_trans (tk-translator 'la64 'LA64))
(each (lambda ((what want inst)) (assert-list-eq what want (tk-ints (tk-native tl_trans inst)))) '(
	("add.d a0, a0, a1" (0x00109484) (add-rr :r1 :r0))
	("sub.d a0, a0, a1" (0x00119484) (sub-rr :r1 :r0))
	("and a0, a0, a1" (0x00149484) (and-rr :r1 :r0))
	("xor a0, a0, a1" (0x00159484) (xor-rr :r1 :r0))
	("mul.d a0, a0, a1" (0x001d9484) (mul-rr :r1 :r0))
	("addi.d a0, a1, 0" (0x02c000a4) (cpy-rr :r1 :r0))
	("addi.d a0, a0, -1" (0x02fffc84) (add-cr -1 :r0))
	("slli.d a0, a0, 3" (0x00410c84) (shl-cr 3 :r0))
	("srai.d a0, a0, 63" (0x0049fc84) (asr-cr 63 :r0))
	("ld.d a0, a1, 8" (0x28c020a4) (load-rcr :r1 8 :r0))
	("ld.w a0, a1, 8" (0x288020a4) (load-rcr-i :r1 8 :r0))
	("ld.bu a0, a1, -1" (0x2a3ffca4) (load-rcr-ub :r1 -1 :r0))
	("st.d a0, a1, 8" (0x29c020a4) (store-rrc :r0 :r1 8))
	("st.b a0, a1, 8" (0x290020a4) (store-rrc-b :r0 :r1 8))
	("the least of 12 bits, ld.d a0, a1, -2048" (0x28e000a4) (load-rcr :r1 -2048 :r0))))
(assert-true "one more than 12 bits is not that" (> (length (tk-native tl_trans '(load-rcr :r1 2048 :r0))) 4))
(assert-eq "a shift of 64 is refused" :nil (tk-native tl_trans '(shl-cr 64 :r0)))
