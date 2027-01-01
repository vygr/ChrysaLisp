(import "lib/table/framing.inc")

(report-header "All of a table's board in the frame")

;where all of the board is seen from, whichever way: how far from the middle its furthest places are, across
;and up, of the half of the frame, the foot and the head, and the left and the right, as far as each other
(defun tf-framed (round up_by flat)
	; (tf-framed round up flat) -> (left right low top)
	(defq round (n2d round) up_by (n2d up_by) lens (const (n2d 0.42)) spread (/ (* lens +double_4) +double_3)
		forward (doubles (neg (* (sin round) (cos up_by))) (neg (sin up_by)) (* (cos round) (cos up_by)))
		right (vec-norm (vec-cross-3d forward (doubles +double_0 +double_1 +double_0))) up (vec-cross-3d right forward))
	(bind '(across high off) (table-fit right up forward spread lens flat))
	(defq wide (lambda (place) (if flat (/ (* off spread) lens) (* spread (+ off (vec-dot place forward)))))
		tall (lambda (place) (if flat off (* lens (+ off (vec-dot place forward))))))
	(cat (table-fit-ends (map (# (/ (- (vec-dot %0 right) across) (wide %0))) *fit_places*))
		(table-fit-ends (map (# (/ (- (vec-dot %0 up) high) (tall %0))) *fit_places*))))
(assert-list-eq "from each chair, low, high, from a side and from straight over it all is in the frame, as near one edge as the other, and fills it"
	'(:t :t :t :t :t :t) (map (lambda ((round up_by flat))
			(bind '(left right low top) (tf-framed round up_by flat))
			(defq near (# (< (abs %0) (const (n2d 0.01)))))
			(and (near (+ left right)) (near (+ low top)) (near (- (max right top) +fit_part))))
		'((0.45 0.62 :nil) (3.59 0.62 :nil) (0.45 0.12 :nil) (0.0 1.5 :nil) (1.57 0.3 :nil) (0.0 1.57 :t))))
;the eye keeps one place as the board turns under it, or a swing from chair to chair is a zoom for each corner
(defq tf_offs (map (lambda (round)
	(defq round (n2d round) up_by (const (n2d 0.62)) lens (const (n2d 0.42))
		forward (doubles (neg (* (sin round) (cos up_by))) (neg (sin up_by)) (* (cos round) (cos up_by)))
		right (vec-norm (vec-cross-3d forward (doubles +double_0 +double_1 +double_0))) up (vec-cross-3d right forward))
	(third (table-fit right up forward (/ (* lens +double_4) +double_3) lens :nil *fit_round*))) '(0.0 0.2 0.45 0.785 1.1 1.3)))
(bind '(tf_least tf_most) (table-fit-ends tf_offs))
(assert-true "fitted all the way round, the board is as far off whichever way it is turned" (< (/ tf_most tf_least) (const (n2d 1.003))))
