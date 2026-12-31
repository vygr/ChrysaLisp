(report-header "Shader fire_lit: a fire's flames, torn, no two the same")

(import "./shade_kit.inc")

(defq lf_px (sk-pixel "fire_lit"))
(defun lf-at (x y &optional heat seconds seed)
	(sk-lit lf_px (list (list 'uv (list x y)) (list 'heat (ifn heat 1.0)) (list 'seconds (ifn seconds 2.0)) (list 'seed (ifn seed 0.25)))))
(defun lf-all (&optional heat seconds seed)
	;a grid of it, 9 across and 8 up
	(map! (# (lf-at (/ (n2q (- (% (!) 9) 4)) 4.0) (/ (n2q (/ (!) 9)) 8.0) heat seconds seed)) '() 0 72))

(defq lf_fire (lf-all))
(assert-list-eq "it is seen through, there is a fire, as much of it as there can be, never more, from red to white hot, never green or blue" '(:t :t :t :t) (list
	(if (shader-seen (first lf_px)) :t)
	(if (some (# (> (last %0) 0.5)) lf_fire) :t)
	(if (every (# (<= 0.0 (last %0) 1.0)) lf_fire) :t)
	(if (every (lambda ((r g b &ignore)) (>= r g b)) lf_fire) :t)))
(assert-list-eq "none at its top, nor at its sides, more of it in its lower half" '(:t :t :t) (list
	(if (every (# (= 0.0 (last (lf-at %0 1.0)))) '(-0.5 0.0 0.5)) :t)
	(if (every (# (= 0.0 (last (lf-at 1.0 %0)) (last (lf-at -1.0 %0)))) '(0.0 0.2 0.6)) :t)
	(> (reduce! (# (+ %0 (last %1))) (list lf_fire) 0.0 0 36)
	(reduce! (# (+ %0 (last %1))) (list lf_fire) 0.0 36 72))))
(assert-list-eq "gone when it has no heat, half there as it is caught" '(:t :t) (list
	(if (every (# (= 0.0 (last %0))) (lf-all 0.0)) :t)
	(if (every (# (sk-near? (/ (last %0) 2.0) (last %1))) lf_fire (lf-all 0.15)) :t)))
(assert-list-eq "its flames move, and another's are not its" '(:t :t) (list
	(not (every (const sk-near?) lf_fire (lf-all 1.0 2.1)))
	(not (every (const sk-near?) lf_fire (lf-all 1.0 2.0 0.75)))))
