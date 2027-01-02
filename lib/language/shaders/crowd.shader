;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the tokens that want each expert, filed together so that a product may have
; them at once: all the wants in the order of their experts, and blocks of up to
; +crowd_lines of those of one expert. What is filed is one more than it is, 0
; none
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int crowd 0)
;how many picks there are, +picked a token
(definput :int wants 8)
(definput :int picks 0)

(defconst slice_wants (* +crowd_slice +picked))

(defun pick-of :int (:int want)
	;the expert it is of
	(int (elem-get work (+ picks (* (/ want +picked) +pick_size) (mod want +picked)))))

(defun filed :int (:int at i)
	(int (elem-get work (+ crowd at i))))
