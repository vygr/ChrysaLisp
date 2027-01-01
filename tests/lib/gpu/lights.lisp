(report-header "GPU: lamps, the nearest of them to a place, for a shader")

(import "lib/gpu/lights.inc")

(defq gl_lamps (map (lambda (x) (list (doubles (n2d x) 0d 0d) (n2d (+ 10 x)) (doubles (n2d x) 1d 2d))) '(9 1 7 3 5 8))
	gl_at (doubles 0d 0d 0d) gl_row (lamps-row gl_lamps gl_at) gl_vals (lamps-vals gl_lamps gl_at))
(assert-eq "four lamps, a place and a reach, and a colour each" (+ (* 4 4) (* 4 3)) (length gl_row))
(assert-list-eq "the nearest first" '(1d 3d 5d 7d) (map (const first) (partition (slice gl_row 0 16) 4)))
(assert-list-eq "each with its reach" '(11d 13d 15d 17d) (map (const last) (partition (slice gl_row 0 16) 4)))
(assert-eq "the same as the inputs of a shader are" (str (apply (const cat) (map (const second) gl_vals))) (str gl_row))
(assert-eq "where there are none, none that light" (length gl_row) (length (lamps-row '() gl_at)))

;flashes, that light what is round and die away
(defq gl_flashes (list (list gl_at 1d 2d 4d 5d) (list gl_at 0d 1d 4d)))
(assert-list-eq "those not yet out" (list (first gl_flashes)) (flashes-left gl_flashes 2d))
(assert-list-eq "half as bright half way, of its own colour, or of the one said" (list (list 0d gl_at 2d 5d) (list 0d gl_at 2d 3d))
	(cat (flashes-lights (most gl_flashes) gl_at 2d 3d) (flashes-lights (rest gl_flashes) gl_at 0.5d 3d)))

;lights, the nearest four and four of none
(defq gl_in (lights-vals (cat (lights-near (map (lambda (d) (light-of gl_at (doubles (n2d d) 0d 0d) 2d gl_at)) '(9 2 7 1 5)) 4) (lights-near (list) 4))))
(assert-list-eq "the inputs of eight lights, the nearest four the nearest first" '(17 (1 2 5 7)) (list (length gl_in) (map! (# (n2i (first (second %0)))) (list gl_in) 0 4)))
(assert-list-eq "one of none has no brightness, and it is lit if any is" (list :t 1d 0d)
	(list (some! (# (= (elem-get (second %0) 3) 0d)) (list gl_in) :t 4 8) (second (last gl_in)) (second (last (lights-vals (lights-near (list) 8))))))
(assert-list-eq "fewer lamps than four, each with its name, and none for the last" '(tone0 -1 tone1 3 tone2 8 tone3 0)
	(reduce! (lambda (out (name (r &ignore))) (push out name (n2i r)))
		(list (lamps-vals (map (# (list (doubles (n2d %0) 0d 0d) 9d (doubles (n2d %0) 1d 1d))) '(8 -1 3)) gl_at)) (list) 4 8))
