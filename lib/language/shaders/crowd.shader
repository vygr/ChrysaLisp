;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the tokens that want each expert, filed together so that a product may have
; them at once: how many want each expert, the first block of each, whose each
; block is, and then the places of the blocks, +product_lines in each, a place
; being one more than the number of a token's pick, 0 for none
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int crowd 0)
;how many picks there are, +picked a token
(definput :int wants 8)
(definput :int picks 0)

(defun pick-of :int (:int want)
	;the expert it is of
	(int (elem-get work (+ picks (* (/ want +picked) +pick_size) (mod want +picked)))))
