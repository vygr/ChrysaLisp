;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a chain of a regexp as a VP function of its own
;
; What lib/text/regexp_make.inc writes for a pattern is this file included
; and one (rx-scan) of its steps: each step is the code of just that test,
; one after another, nothing left to look up as it runs but the tables of
; the classes. It does what (rx-chain) of lib/text/lisp.vp does with the
; same steps, and is called in its place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(include "lib/asm/func.inc")
(include "./regexp_ops.inc")

(defq +scan_table 256 +scan_tables_most 5)

(defun scan-char () (vp-load-rcr-ub at 0 ch))

(defun scan-look (index)
	;ch not 0 if it is in the class of an index, by a register of its table
	;if it was given one
	(if (< index +scan_tables_most)
		(vp-load-rrr-ub (elem-get tables index) ch ch)
		(vp-add-rr tabs ch)
		(vp-load-rcr-ub ch (* +scan_table (inc index)) ch)))

(defun scan-test (kind index one bound to)
	;the character at the place is one the test passes, or on to a label.
	;bound if the 0 after a text's last would pass it
	(if bound (gotoif `(,at >= ,end) to))
	(unless (= kind +rx_any)
		(scan-char)
		(cond
			((= one -1)
				(scan-look index)
				(gotoif (list ch (if (= kind +rx_in) '= '/=) 0) to))
			((gotoif (list ch (if (= kind +rx_in) '/= '=) one) to)))))

(defun scan-take (kind index one bound least most sure to)
	;a test's characters, from least to most of them, 1 or -1 all there
	;are; sure if the first is known to pass
	(defq out (sym (cat "out_" (str step))) again (sym (cat "again_" (str step))))
	(cond
		((= most 1)
			(unless sure (scan-test kind index one bound (if (= least 1) to out)))
			(vp-add-cr 1 at)
			(if (= least 0) (vp-label out)))
		(:t (when (= least 1)
				(unless sure (scan-test kind index one bound to))
				(vp-add-cr 1 at))
			(cond
				((= kind +rx_any) (vp-cpy-rr end at))
				(:t (vp-label again)
					(scan-test kind index one bound out)
					(vp-add-cr 1 at)
					(goto again)
					(vp-label out))))))

(defun scan-line-edge (from off to)
	;on past if the place is an end of the text, or a line feed is beside it
	(defq out (sym (cat "out_" (str step))))
	(gotoif (list at '= from) out)
	(vp-load-rcr-ub at off ch)
	(gotoif `(,ch /= ,+char_lf) to)
	(vp-label out))

(defun scan-whole-edge (index to)
	(gotoif `(,at = ,base) out)
	(gotoif `(,at = ,end) out)
	(vp-load-rcr-ub at -1 ch)
	(scan-look index)
	(gotoif `(,ch /= 0) out)
	(scan-char)
	(scan-look index)
	(gotoif `(,ch = 0) to)
	(vp-label out))

(defun scan-word-edge (index edge to)
	;on past if the place is a whole word's edge, or a \b or a \B
	(defq out (sym (cat "out_" (str step))))
	(if (= edge +rx_edge_whole) (scan-whole-edge index to)
		(vp-xor-rr was was)
		(gotoif `(,at = ,base) out)
		(vp-load-rcr-ub at -1 ch)
		(scan-look index)
		(vp-cpy-rr ch was)
		(vp-label out)
		;the 0 after a text's last is of no word
		(scan-char)
		(scan-look index)
		(gotoif (list ch (if (= edge +rx_edge_is) '= '/=) was) to)))

(defun rx-scan (name way used run_step steps)
	;the function of a chain. A step is (kind index one bound least most
	;sure to): a class's place, its one character or -1, and where a failure
	;goes; a literal's is its characters' codes in index. The run_step is the
	;first to take any if it is a run, else -1
	(def-func name)
		;inputs
		;:r0 = text's first byte (pubyte)
		;:r1 = place to look from (long)
		;:r2 = text's length (long)
		;:r3 = tables, the first set's then each class's (pubyte)
		;:r4 = match (plong)
		;outputs
		;:r0 = match's end, or -1 (long)
		;trashes
		;:r1-:r14

		(vp-rdef (base start end tabs rec at ch run t0 t1 t2 t3 t4 was))
		(defq tables (list t0 t1 t2 t3 t4))

		(entry `(,base ,start ,end ,tabs ,rec))

		(vp-add-rr base start)
		(vp-add-rr base end)
		(each! (lambda (table) (vp-lea-rcr tabs (* +scan_table (inc (!))) table))
			(list tables) 0 (min used +scan_tables_most))
	(vp-label 'starts)
		(cond
			((= way +rx_way_any)
				(gotoif `(,start > ,end) 'none))
			(:t (loop-start)
					(gotoif `(,start >= ,end) 'none)
					(vp-load-rcr-ub start 0 ch)
					(vp-load-rrr-ub tabs ch ch)
					(breakif (list ch (if (= way +rx_way_in) '/= '=) 0))
					(vp-add-cr 1 start)
				(loop-end)))
		(vp-cpy-rr start at)
		(if (>= run_step 0) (vp-cpy-rr start run))
		(each (lambda ((kind index one bound least most sure to))
				(defq step (!))
				(cond
					((<= kind +rx_any)
						(scan-take kind index one bound least most sure to)
						;the first to take any, a run of them
						(if (eql (!) run_step) (vp-cpy-rr at run)))
					((= kind +rx_lit)
						(when bound (vp-lea-rcr at (length index) ch) (gotoif `(,ch > ,end) to))
						(each (lambda (c) (vp-load-rcr-ub at (!) ch) (gotoif `(,ch /= ,c) to)) index)
						(vp-add-cr (length index) at))
					((= kind +rx_bol)
						(if (= index +rx_text) (gotoif `(,at /= ,base) to) (scan-line-edge base -1 to)))
					((= kind +rx_eol) (scan-line-edge end 0 to))
					((= kind +rx_word) (scan-word-edge index least to))
					(:t (vp-cpy-rr at ch)
						(vp-sub-rr base ch)
						(vp-store-rrc ch rec (* +long_size (inc index))))))
			steps)
		;every step passed
		(vp-sub-rr base start)
		(vp-store-rrc start rec 0)
		(vp-sub-rr base at)
		(vp-cpy-rr at base)
		(exit `(,base))
		(vp-ret)
	;no match has the character at the place in it
	(vp-label 'fail_at)
		(vp-lea-rcr at 1 start)
		(goto 'starts)
	;nor starts in the run just passed
	(vp-label 'fail_run)
		(vp-add-cr 1 start)
		(gotoif `(,run <= ,start) 'starts)
		(vp-cpy-rr run start)
		(goto 'starts)
	(vp-label 'fail)
		(vp-add-cr 1 start)
		(goto 'starts)
	(vp-label 'none)
		(vp-cpy-cr -1 base)
		(exit `(,base))
		(vp-ret)
	(def-func-end))
