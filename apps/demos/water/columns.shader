;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a field, lib/mesh/field.inc: a cluster of basalt columns of
; its numbers, which stones.inc makes of a stone's picks. As the lava
; cracked cooling: six sided, upright along y, packed edge to edge,
; a thin crack between, their tops stepping down from a high side, each
; broken off askew.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;each column, where it stands, x and z, how high its top is and how askew
;it is broken off, across and along, five numbers; and how many, no more
;than 19
(defbuffer columns :float :read)
(definput :int columns_n 0)

;how wide a six sided column is across its flats of across its corners,
;how thick it is, and how near one must be to count
(defconst hex_across 0.866 column_thick 0.132 column_reach 0.4)

(defun field :float (:vec3 p)
	(defq d 1.0)
	(for (i 0 19)
		(if (< i columns_n)
			(progn
				(defq cx (elem-get columns (* i 5)) cz (elem-get columns (+ (* i 5) 1))
					qx (abs (- (:x p) cx)) qz (abs (- (:z p) cz)))
				;only the columns near enough to count
				(if (< (+ qx qz) column_reach)
					(setq d (min d (max
						(- (max (+ (* qx hex_across) (* qz 0.5)) qz) column_thick)
						(max (- -1.0 (:y p)) (- (:y p) (+ (elem-get columns (+ (* i 5) 2))
							(* (elem-get columns (+ (* i 5) 3)) (- (:x p) cx))
							(* (elem-get columns (+ (* i 5) 4)) (- (:z p) cz))))))))))))
	d)
