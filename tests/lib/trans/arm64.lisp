(report-header "To arm64: instructions as the Arm manual has them; what they do is in lib/asm/vp_spec")
(import "./trans_kit.inc")

;:r0 is x0 and :r1 x1, worked by hand from the encodings of the Arm
;Architecture Reference Manual for A-profile, DDI 0487, chapter C6
(defq ta_trans (tk-translator 'arm64 'ARM64))
(each (lambda ((what want inst)) (assert-list-eq what want (tk-ints (tk-native ta_trans inst)))) '(
	;of the extended register, (uxtx 0), so it is of the stack pointer too
	("add x0, x0, x1, uxtx" (0x8b216000) (add-rr :r1 :r0))
	("sub x0, x0, x1, uxtx" (0xcb216000) (sub-rr :r1 :r0))
	("eor x0, x0, x1" (0xca010000) (xor-rr :r1 :r0))
	("madd x0, x1, x0, xzr" (0x9b007c20) (mul-rr :r1 :r0))
	("mov x0, x1" (0xaa0103e0) (cpy-rr :r1 :r0))
	("mov x0, #5" (0xd28000a0) (cpy-cr 5 :r0))
	("sub x0, x0, #1" (0xd1000400) (sub-cr 1 :r0))
	("lsl x0, x0, #3" (0xd37df000) (shl-cr 3 :r0))
	("asr x0, x0, #63" (0x937ffc00) (asr-cr 63 :r0))
	("ldur x0, [x1, #8]" (0xf8408020) (load-rcr :r1 8 :r0))
	("ldurb w0, [x1, #-1]" (0x385ff020) (load-rcr-ub :r1 -1 :r0))
	("ldr x0, [x1, #256], past the 9 bits of one" (0xf9408020) (load-rcr :r1 256 :r0))
	("stur x0, [x1, #8]" (0xf8008020) (store-rrc :r0 :r1 8))
	("fadd d9, d9, d8, :d0 is d8" (0x1e682929) (add-dd :d0 :d1))))

(defun ta-body (&rest insts)
	; (ta-body inst ...) -> (num ...)
	;of a function's body, which the prepass takes to be what is after the 8
	;of a header: as many of no code are put for it
	(tk-ints (apply (const tk-native) (cat (list ta_trans) (map (lambda (&ignore) '(trash :r9)) '(1 2 3 4 5 6 7 8)) insts))))
(each (lambda ((what want &rest insts)) (assert-list-eq what want (apply (const ta-body) insts))) '(
	("two loads side by side are ldp x0, x2, [x1, #16]" (0xa9410820 0xd65f03c0) (load-rcr :r1 16 :r0) (load-rcr :r1 24 :r2) (ret))
	("in either order" (0xa9410820 0xd65f03c0) (load-rcr :r1 24 :r2) (load-rcr :r1 16 :r0) (ret))
	("two stores are stp x0, x2, [x1, #-16]" (0xa93f0820 0xd65f03c0) (store-rrc :r0 :r1 -16) (store-rrc :r2 :r1 -8) (ret))
	("a load that moves the base is not one of two" (0xf8410021 0xf8418022 0xd65f03c0) (load-rcr :r1 16 :r1) (load-rcr :r1 24 :r2) (ret))
	("nor are two that are not side by side" (0xf8410020 0xf8420022 0xd65f03c0) (load-rcr :r1 16 :r0) (load-rcr :r1 32 :r2) (ret))))
(assert-eq "a shift of 64 is refused" :nil (tk-native ta_trans '(shl-cr 64 :r0)))
