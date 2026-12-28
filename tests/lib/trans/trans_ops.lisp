(report-header "The ops of a translator's records: the VP's own first, by their numbers, then each prepass's")
(import "lib/asm/ops.inc")
(import "lib/trans/trans_ops.inc")

(assert-list-eq "the VP's are numbered as they are" +vp_emit_ops (slice +trans_ops 0 (length +vp_emit_ops)))
(assert-eq "none is there twice" (length +trans_ops) (length (unique (sort (map (const str) +trans_ops)))))
(assert-eq "and all are there" (length +trans_ops)
	(reduce (# (+ %0 (length %1))) (list +vp_emit_ops +trans_arm64_ops +trans_x86_64_ops +trans_riscv64_ops +trans_la64_ops) 0))
;a call fused with those by it is the first, in the middle or the last, of
;each kind of call, and (trans-call-fusion) has one table of them
(defq to_calls (reduce (lambda (out kind) (cat out (map (# (cat "call" kind "-" %0)) '("h" "m" "t")))) '("" "-r" "-rc" "-p") (list)))
(each (lambda ((cpu ops))
		(assert-list-eq (cat "the calls of " cpu " in the one order") (map (# (cat cpu "-" %0)) to_calls) (map (const str) ops)))
	(list (list "riscv64" +trans_riscv64_ops) (list "la64" +trans_la64_ops) (list "arm64" (slice +trans_arm64_ops -13 -1))))
