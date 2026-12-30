;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What of a box is in a shape, ./shape.shader, by the middles of the cells
; it is cut up in: a kernel, a cell to each run of it, x the quickest, then
; z, then y. ./solids.inc runs it, on the CPU, as what is asked is small.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shape.shader")

(defbuffer cells :float :write)
;the low corner of the first cell, how big each is, and how many there are
;along x and along z
(definput :vec3 low size)
(definput :int along deep)

(defun main :void (:int i)
	(defq layer (/ i along) x (- i (* layer along)) y (/ layer deep) z (- layer (* y deep))
		off (:x (shape-at (+ low (* size (+ (vec3 (float x) (float y) (float z)) 0.5))) 0)))
	(elem-set cells i (if (<= off 0.0) 1.0 0.0)))
