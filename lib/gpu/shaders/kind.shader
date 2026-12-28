;What a face, a leaf or a mark is of, a kind, comes to a pixel as a float: a
;vertex gives it, and it is blended with those of the corners round it, all
;the same, so it is near its number and not it. A kind has a name, in an
;(enums) of a file of names that the Lisp that gives it imports too, and is
;asked for by it, here, never by a bare half, (< kind 6.5).

(defun is-kind :bool (:float kind :int which)
	;is it that one
	(and (> kind (- (float which) 0.5)) (< kind (+ (float which) 0.5))))

(defun kind-to :bool (:float kind :int last)
	;is it that one, or one before it
	(< kind (+ (float last) 0.5)))

(defun kind-from :bool (:float kind :int first)
	;is it that one, or one after it
	(> kind (- (float first) 0.5)))
