;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the query of each of so many tokens finds in each column, and what the
; column keeps after them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./delta_turn.shader")

(definput :int to 0)

(defproduct work +delta_some)

(defconst across (/ (+ +delta_some +head) +product_rows))

(defun row-of :int (:int block row)
	(+ (* (mod block across) +product_rows) row))

(defun left :vec4 (:int block line k)
	(work4 (+ change (* (column-of block line across) +delta_some) k)))

(defun right :vec4 (:int block row k)
	(defq r (row-of block row) column (column-of block 0 across) which (which-of column) out (vec4 0.0)
		at (+ (unit-at (* turn +delta_some) (/ column +head (/ value_heads key_heads)) k) (- r +delta_some)))
	(if (< r +delta_some) (setq out (work4 (+ near (* (+ (* which +delta_some) r) twice) +delta_some k)))
		(setq out (* (gate4 which k 3) (vec4 (elem-get work at) (elem-get work (+ at +heads_wide)) (elem-get work (+ at (* 2 +heads_wide))) (elem-get work (+ at (* 3 +heads_wide)))))))
	out)

(defun start :float (:int block line row)
	(defq r (row-of block row) column (column-of block line across) which (which-of column))
	(if (< r +delta_some) (* (gate which r 2) (elem-get work (+ asked (* column twice) +delta_some r)))
		(* (gate which (- +delta_some 1) 2) (elem-get work (+ heads (* column +head) (- r +delta_some))))))

(defun place :int (:int block line row)
	(defq r (row-of block row) column (column-of block line across) token (+ (* turn +delta_some) r))
	(if (>= r +delta_some) (+ heads (* column +head) (- r +delta_some))
		(if (< token tokens) (+ to (* token +heads_wide) column) -1)))
