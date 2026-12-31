;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a regexp's states as a VP function of its own
;
; What lib/text/regexp_make.inc writes for a pattern is this file included
; and one (rx-walk) of its states, lib/text/regexp_states.inc: each state
; is the code of where the next character takes it, so nothing is looked
; up as it runs but the kind of each character.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(include "lib/asm/func.inc")

;how often a small letter and a space are in a text, to any other's 1, no
;more than a guess
(defq +often_letter 30 +often_space 150)

(defun walk-label (tag index)
	; (walk-label tag index) -> sym
	;the label of a state, or of the end of them all, -1
	(sym (cat tag (if (= index -1) "done" (str index)))))

(defun walk-often (kind_of)
	; (walk-often kind_of) -> (sum ...)
	;how much of a text is of the kinds before each, and of them all
	(defq often (map (lambda (&ignore) 1) (cat kind_of (list 0))))
	(each (lambda (kind)
			(elem-set often kind (+ (elem-get often kind)
				(cond ((<= (ascii-code "a") (!) (ascii-code "z")) +often_letter)
					((= (!) (ascii-code " ")) +often_space) (1))))) kind_of)
	(reduce (# (push %0 (+ (last %0) %1))) often (list 0)))

(defun walk-split (rows lo hi)
	; (walk-split rows lo hi) -> index
	;where to part the rows so that neither side has much more of a text
	(defq sum-to (# (elem-get often (if (= %0 0) 0 (inc (first (elem-get rows (dec %0)))))))
		from (sum-to lo) to (sum-to hi) best -1 cost 0)
	(each! (lambda ()
			(defq at (sum-to (!)) side (max (- at from) (- to at)))
			(if (or (= best -1) (< side cost)) (setq best (!) cost side))) '() (inc lo) hi)
	best)

(defun walk-rows (tag rows ends leaf)
	; (walk-rows tag rows ends leaf)
	;on by the character's kind in ch: some of the rows left go at each
	;branch, and (leaf target hit end) writes what is done at the one it
	;comes to, end if that is the last. The last row is not gone to past the leaf if it may be the end
	(defq todo (list (list :nil 0 (length rows))))
	(while (defq part (pop todo))
		(bind '(at_label lo hi) part)
		(if at_label (vp-label at_label))
		(while (> (- hi lo) 1)
			(defq mid (walk-split rows lo hi) below (first (elem-get rows (dec mid))))
			(bind '(& target hit) (elem-get rows mid))
			(cond
				((and (= (- hi mid) 1) (not hit) (nand ends (= hi (length rows))))
					(gotoif `(,ch > ,below) (walk-label tag target)))
				(:t (defq half (sym (cat "part_" (str (++ parts)))))
					(gotoif `(,ch > ,below) half)
					(push todo (list half mid hi))))
			(setq hi mid))
		(bind '(& target hit) (elem-get rows lo))
		(leaf target hit (= lo (dec (length rows))))))

(defun walk-begin (prefix edge rows from off)
	;the state to begin in at a place, by the character beside it, none
	;looked at if it is the one whatever that is
	(defq target (second (first rows)))
	(cond
		((and (= (length rows) 1) (= edge target)) (goto (walk-label prefix target)))
		(:t (gotoif (list at '= from) (walk-label prefix edge))
			(vp-load-rcr-ub at off ch)
			(vp-load-rrr-ub kinds ch ch)
			(walk-rows prefix rows :nil (lambda (target &ignore) (goto (walk-label prefix target)))))))

(defun rx-walk (name kind_of forward back)
	;the function of a program's states. A machine is (edge starts states),
	;the state to begin in at the text's edge, or by the character passed,
	;and each state (at_edge rows), a row (last target hit)
	(def-func name)
		;inputs
		;:r0 = text's first byte (pubyte)
		;:r1 = place to look from (long)
		;:r2 = text's length (long)
		;:r3 = match (plong)
		;outputs
		;:r0 = match's end, or -1 (long)
		;trashes
		;:r1-:r7

		(vp-rdef (base low end rec kinds at ch found))
		(defq parts 0 often (walk-often kind_of))

		(entry `(,base ,low ,end ,rec))

		(vp-lea-pr 'kinds kinds)
		(vp-add-rr base low)
		(vp-add-rr base end)
		(vp-xor-rr found found)
		(vp-cpy-rr low at)
		;on from the place, to the end of the leftmost match
		(bind '(edge starts states) forward)
		(walk-begin "ahead_" edge starts base -1)
		(each (lambda ((at_edge rows))
				(vp-label (walk-label "ahead_" (!)))
				(vp-load-rcr-ub at 0 ch)
				(vp-add-cr 1 at)
				(vp-load-rrr-ub kinds ch ch)
				(defq state (!))
				(walk-rows "ahead_" rows :t (lambda (target hit end_kind)
						;the 0 is the end of the text if it is past it
						(when end_kind
							(defq inside (sym (cat "inside_" (str state))))
							(gotoif `(,at <= ,end) inside)
							(if at_edge (vp-cpy-rr end found))
							(goto 'ahead_done)
							(vp-label inside))
						(if hit (vp-lea-rcr at -1 found))
						(goto (walk-label "ahead_" target)))))
			states)
	(vp-label 'ahead_done)
		(gotoif `(,found = 0) 'none)
		(vp-cpy-rr found at)
		(vp-sub-rr base found)
		(vp-store-rrc found rec (* 2 +long_size))
		;back from its end, to the first place one that ends there begins
		(bind '(edge starts states) back)
		(walk-begin "back_" edge starts end 0)
		(each (lambda ((at_edge rows))
				(vp-label (walk-label "back_" (!)))
				(gotoif `(,at < ,low) 'back_done)
				(defq inside (sym (cat "after_" (str (!)))))
				(gotoif `(,at /= ,base) inside)
				(if at_edge (vp-cpy-rr at found))
				(goto 'back_done)
				(vp-label inside)
				(vp-load-rcr-ub at -1 ch)
				(vp-sub-cr 1 at)
				(vp-load-rrr-ub kinds ch ch)
				(walk-rows "back_" rows :nil (lambda (target hit &ignore)
						(if hit (vp-lea-rcr at 1 found))
						(goto (walk-label "back_" target)))))
			states)
	(vp-label 'back_done)
		(vp-sub-rr base found)
		(vp-store-rrc found rec 0)
		(vp-store-rrc found rec +long_size)
		(vp-load-rcr rec (* 2 +long_size) base)
		(exit `(,base))
		(vp-ret)
	(vp-label 'none)
		(vp-cpy-cr -1 base)
		(exit `(,base))
		(vp-ret)
	(vp-label 'kinds)
		(apply (const vp-byte) kind_of)
	(def-func-end))
