(report-header "To x86_64: instructions as Intel's manual has them; what they do is in lib/asm/vp_spec")
(import "./trans_kit.inc")

;:r0 is rax, :r1 rcx, :r4 rbp, :r7 r8, worked by hand from the Software
;Developer's Manual, volume 2: a REX prefix, the op, a ModRM byte, a
;constant, the same for both ABIs but in what calls out of the VP
(defq tx_both (map (# (tk-translator 'x86_64 %0)) '(AMD64 WIN64)))
(each (lambda ((what want inst))
		(assert-list-eq what (list want want) (map (# (if (defq native (tk-native %0 inst)) (hex-encode native))) tx_both))) '(
	("add rax, rcx" "4801C8" (add-rr :r1 :r0))
	("mov rax, rcx" "4889C8" (cpy-rr :r1 :r0))
	("inc rax" "48FFC0" (add-cr 1 :r0))
	("add rax, 100" "4883C064" (add-cr 100 :r0))
	("shl rax, 3" "48C1E003" (shl-cr 3 :r0))
	("mov rax, [rcx+8]" "488B4108" (load-rcr :r1 8 :r0))
	("mov [rcx+8], rax" "48894108" (store-rrc :r0 :r1 8))
	("mov rax, [r8]" "498B00" (load-rcr :r7 0 :r0))
	;rbp and rsp as a base have forms of their own
	("mov rax, [rbp+0]" "488B4500" (load-rcr :r4 0 :r0))
	("mov rax, [rsp+8]" "488B442408" (load-rcr :rsp 8 :r0))
	("mov rax, [rcx+128]" "488B8180000000" (load-rcr :r1 128 :r0))
	;a REX of nothing, 40, is there and says nothing
	("addsd xmm1, xmm0" "F2400F58C8" (add-dd :d0 :d1))
	("ret" "C3" (ret))))
