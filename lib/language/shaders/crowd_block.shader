;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what a block of a product is of a crowd's: whose it is, which of the wants are
; its lines, and how many of them there are
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./crowd.shader")

(defun block-first :int (:int one)
	(filed +crowd_first one))

(defun block-whose :int (:int one)
	(- (filed +crowd_whose one) 1))

(defun block-lines :int (:int one)
	;all there are of its expert from its first on
	(defq e (block-whose one))
	(min (- (+ (filed +crowd_at e) (filed +crowd_all e)) (block-first one)) +crowd_lines))
