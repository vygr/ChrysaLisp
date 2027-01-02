;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the most likely of a great many, +best of them in order, by going through so
; many at a time and then the best of each of those, again and again. A list is
; how much each of its is and then which each is, as ./blank.shader leaves it
; where there is none. Each number finds its own place, by how many are more
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

;how much each is, for some rows, and how many there are of a row
(definput :int from 0)
(definput :int count 1)
;are they lists, or only how much each is
(definput :int lists 0)
;how many lists are made of a row
(definput :int made 1)
;where a list of a row is whose last is the least that is of any use, less than 0 if that is not known, and how far from a
;row's to the next
(definput :int least -1)
(definput :int apart 0)
(definput :int to 0)

(defun much-at :int (:int row c)
	(if (= lists 1) (+ from (* row (/ count +best) +best_two) (* (/ c +best) +best_two) (mod c +best)) (+ from (* row count) c)))

(defun main :void (:int i)
	(defq row (/ i count) c (- i (* row count)) at (much-at row c) much (elem-get work at) place 0)
	(if (<= much -1e30f) (return))
	(when (>= least 0) (if (< much (elem-get work (+ least (* row apart) +best -1))) (return)))
	(defq once (if (= lists 1) (* +best_lists +best) +part) one (/ c once) start (* one once))
	(for (k 0 +part)
		(defq d (+ start k))
		(when (or (>= k once) (>= d count)) (break))
		(defq other (elem-get work (much-at row d)))
		;of two that are as much the first is before the other
		(when (or (> other much) (and (= other much) (< d c)))
			(setq place (+ place 1))
			(if (>= place +best) (return))))
	(defq out (+ to (* (+ (* row made) one) +best_two) place))
	(elem-set work out much)
	(elem-set work (+ out +best) (if (= lists 1) (elem-get work (+ at +best)) (float c))))
