(report-header "Maths of fixeds, against the same of doubles, and the random numbers")

;what a fixed can tell of an answer is 1/65536, so two of those is near
(defq +mc_near (/ 2.0 65536.0) mc_angles (map! (# (* (n2f (- (!) 200)) (const (n2f 0.137)))) '() 0 400))
(defun mc-far (fn vals)
	;those of vals of which fn of the fixed is not near fn of the double
	(filter (# (> (abs (- (fn %0) (n2q (fn (n2d %0))))) +mc_near)) vals))
(assert-list-eq "sin, over four turns each way" '() (mc-far sin (map (const n2q) mc_angles)))
(assert-list-eq "cos" '() (mc-far cos (map (const n2q) mc_angles)))
(assert-list-eq "sqrt, small to large" '() (mc-far sqrt '(0.0 0.001 0.25 0.5 2.0 3.0 10.0 1000.0 30000.0)))
(assert-list-eq "sqrt of whole numbers" '(0 1 4 100) (map (const sqrt) '(0 1 16 10000)))
(assert-error "sqrt of one below 0" (sqrt -1.0) {(sqrt num) wrong_types})

;500 of 5 with one of them never had is once in ten to the 48
(defq mc_got (map! (lambda () (random 5)) '() 0 500))
(assert-list-eq "random of 5 is each of 0 to 4, and no other" '(0 1 2 3 4) (sort (merge (list) mc_got) (const -)))
(assert-true "of a fixed, a part of it" (every (# (and (>= %0 0.0) (< %0 0.5))) (map! (lambda () (random 0.5)) '() 0 500)))
(assert-list-eq "of 1 and of 0, 0" '(0 0) (list (random 1) (random 0)))
(assert-error "of a str" (random "5") {(random num) wrong_types})
