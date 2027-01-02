;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a group of tokens that is whole made one key of the index: the mean of
; theirs, brought to the one size and turned by where the first of them is
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int key_much 0)
;the first group of these, what was kept of each token, and where the keys go
(definput :int first 0)
(definput :int kept 0)
(definput :int keys 0)

(defun mean :float (:int at c)
	(* 0.25 (+ (elem-get state (+ at c)) (elem-get state (+ at c +index_head)) (elem-get state (+ at c (* 2 +index_head))) (elem-get state (+ at c (* 3 +index_head))))))

(defun main :void (:int i)
	(defq group (+ first (/ i +index_head)) c (- i (* (/ i +index_head) +index_head)) at (+ kept (* group +index_group +index_head)) sum 0.0)
	(for (k 0 +index_head)
		(defq one (mean at k))
		(setq sum (+ sum (* one one))))
	(defq size (under-root (/ sum (float +index_head))) x (* (mean at c) size (+ 1.0 (half key_much c))))
	(when (< c (* 2 +full_turned))
		(defq other (other-of c))
		(setq x (turned x (* (mean at other) size (+ 1.0 (half key_much other))) c (float (* group +index_group)))))
	(elem-set state (+ keys (* group +index_head) c) x))
