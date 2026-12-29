;docs/apps/voxel.md: a cell of 8 by 8 by 8, its two bits a voxel, and its colours, make what is seen
(defq s (dia-scene) +unit 8 +pitch 160.0 +red 0xffe0604c +cream 0xfff4ecd8 +grey 0xffb8c0c8 +dark 0xff5c6670)
(defun there? (x y z)
	; (there? x y z) -> :t | :nil
	;a ball in the cell
	(defq x (- (n2q x) 3.5) y (- (n2q y) 3.5) z (- (n2q z) 3.5))
	(< (+ (* x x) (* y y) (* z z)) 15.0))
(defun ink? (y)
	; (ink? y) -> :t | :nil
	;in bands
	(< (% (+ y 1) 4) 2))
(each (lambda ((name of ink paper))
		(defq left (+ 60.0 (* (n2q (!)) +pitch)) items (list) y 0)
		;the furthest first. One with a voxel on all three sides that are seen is not
		(while (< y 8)
			(defq z 0)
			(while (< z 8)
				(defq x 0)
				(while (< x 8)
					(defq fill (if (ink? y) ink paper))
					(and (/= fill 0) (there? x y z)
							(notevery (lambda ((x y z)) (and (there? x y z) (/= (if (ink? y) ink paper) 0)))
								(list (list (inc x) y z) (list x (inc y) z) (list x y (inc z))))
						(push items (dia-cube (list x y z) '(1 1 1) +unit fill 1 0.6)))
					(++ x))
				(++ z))
			(++ y))
		;the edges of the cell, behind it
		(each (lambda ((a b c d e f))
				(bind '(x y) (dia-iso a b c +unit))
				(bind '(x1 y1) (dia-iso d e f +unit))
				(dia-shape s (cwb-d-line (+ left x) (+ 70.0 y) (+ left x1) (+ 70.0 y1)) :stroke +grey :width 1.0))
			'((0 0 0 8 0 0) (0 0 0 0 8 0) (0 0 0 0 0 8) (8 0 0 8 8 0) (0 8 0 8 8 0) (0 8 0 0 8 8) (0 0 8 0 8 8) (8 0 0 8 0 8) (0 0 8 8 0 8)))
		(dia-put s :nil (list (cwb-group items) 0 0) left 70)
		(dia-say s name (- left 56.0) 158 12 :t +dia_ink)
		(each (# (dia-say s %0 (- left 56.0) (+ 174 (* 14 (!))) 11)) of))
	(list
		(list "voxels" '("1 there, 0 not") +grey +grey)
		(list "inks" '("1 ink, dark here," "0 paper, light") +dark +cream)
		(list "with the cell's colours" '("ink lacquer," "paper white") +red +cream)
		(list "or one that is none" '("ink lacquer, paper 0:" "seen, shone and flown" "through") +red 0)))
(diagram "voxel_cell" (dia-scene-doc s))
