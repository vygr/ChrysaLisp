(report-header "What carries what stands of a wreck, done in VP: (wreck-spread-ring) (wreck-spread-floor) (wreck-unheld)")

(import "lib/wreck/wreck.inc")

;each beside the Lisp it took over, of storeys at random, more or less of
;them gone
(defun tr-spread (next got beside most)
	; (tr-spread next got beside most) -> got
	;those beside one reached, reached, one further each time
	(defq d 0)
	(while (and (nempty? next) (<= d most))
		(defq now next next (list) d (inc d))
		(each (lambda (c) (each (# (when (= (elem-get got %0) -1) (elem-set got %0 d) (push next %0))) (beside c))) now))
	got)

(defun tr-ring (cells at under under_at perim most)
	; (tr-ring cells at under under_at perim most) -> nums
	(defq got (nums) next (list) there? (# (/= (elem-get cells (+ at %0)) -1)))
	(times perim
		(push got (if (and (there? (!)) (/= (elem-get under (+ under_at (!))) -1)) 0 -1))
		(if (= (last got) 0) (push next (!))))
	(tr-spread next got (lambda (c) (filter there? (list (% (inc c) perim) (% (+ c perim -1) perim)))) most))

(defun tr-line (from along long)
	; (tr-line from along long) -> (c ...)
	(defq out (list))
	(times long (push out (+ from (* (!) along)))))

(defun tr-floor (cells at ring walled ni nj most)
	; (tr-floor cells at ring walled ni nj most) -> nums
	(defq n (* ni nj) got (nums) next (list) there? (# (/= (elem-get cells (+ at %0)) -1)))
	(times n (push got -1))
	(each (# (and (= %0 0) (there? %1) (elem-set got %1 0))) ring walled)
	;the lines across the short way, both ends by a wall
	(defq ends (cat got))
	(each (lambda ((lines apart long along))
			(when (<= long lines)
				(times lines
					(defq line (tr-line (* (!) apart) along long))
					(and (= (elem-get ends (first line)) (elem-get ends (last line)) 0) (every there? line)
						(each (# (elem-set got %0 0)) line)))))
		(list (list nj ni ni 1) (list ni 1 nj ni)))
	(each (# (if (= %0 0) (push next (!)))) got)
	(tr-spread next got (lambda (c)
		(defq i (% c ni) out (list))
		(if (> i 0) (push out (dec c)))
		(if (< i (dec ni)) (push out (inc c)))
		(if (>= c ni) (push out (- c ni)))
		(if (< c (- n ni)) (push out (+ c ni)))
		(filter there? out)) most))

(defun tr-cells (n gone)
	; (tr-cells n gone) -> nums
	;n cells, one in so many of them empty, -1
	(defq out (nums))
	(times n (push out (if (= (random gone) 0) -1 (random 5000)))))

(defun tr-walled (ni nj)
	; (tr-walled ni nj) -> nums
	;the square of a floor at the foot of each cell round it
	(defq out (nums))
	(times ni (push out (+ (!) (* (dec nj) ni))))
	(times nj (push out (- (* (- nj (!)) ni) 1)))
	(times ni (push out (- ni (!) 1)))
	(times nj (push out (* (!) ni))))

(defq tr_wrong (list 0 0 0) tr_seen (Fset 11))
(times 300
	(defq ni (inc (random 9)) nj (inc (random 9)) n (* ni nj) perim (* 2 (+ ni nj)) most (random 4)
		gone (elem-get '(2 3 6 20 60) (random 5)) walls (tr-cells (* 3 perim) gone) floors (tr-cells (* 3 n) gone) walled (tr-walled ni nj))
	(each (lambda (row)
			(defq ring (wreck-spread-ring walls (* row perim) walls (* (dec row) perim) perim most)
				bays (wreck-spread-floor floors (* row n) ring walled ni nj most) few (wreck-unheld floors (* row n) bays 1) old (list))
			(each (# (and (/= (elem-get floors (+ (* row n) (!))) -1) (not (<= 0 %0 1)) (push old (!)))) bays)
			(each (# (. tr_seen :insert %0)) bays)
			(setq tr_wrong (map (# (if %1 %0 (inc %0))) tr_wrong
				(list (eql ring (tr-ring walls (* row perim) walls (* (dec row) perim) perim most))
					(eql bays (tr-floor floors (* row n) ring walled ni nj most))
					(eql (str few) (str old))))))
		'(1 2)))
(assert-list-eq "each ring, floor and list of those to ask as the Lisp has it, some not reached and some near and far" '((0 0 0) :t) (list
	tr_wrong
	(if (every (# (. tr_seen :find %0)) '(-1 0 1 2 3 4)) :t)))

(assert-list-eq "a ring all there stands on what is under it" '(0 0 0 0 0 0) (wreck-spread-ring (nums 1 1 1 1 1 1) 0 (nums 1 1 1 1 1 1) 0 6 2))
(assert-list-eq "over a hole, how far from its ends, and none past most and one more"
	'(0 1 2 -1 2 1) (wreck-spread-ring (nums 1 1 1 1 1 1) 0 (nums 1 -1 -1 -1 -1 -1) 0 6 1))
(assert-list-eq "a floor three by three on all its walls but one corner's, it held by those beside it" '(0 0 0 0 0 0 1 0 0)
	(wreck-spread-floor (nums 1 1 1 1 1 1 1 1 1) 0 (nums -1 0 0 0 0 0 0 0 0 0 0 -1) (tr-walled 3 3) 3 3 1))
(assert-list-eq "those standing and not held, none of the ones gone" '(2 3) (wreck-unheld (nums 5 -1 7 8) 0 (nums 0 -1 -1 3) 2))

(assert-error "a ring past the end of its cells" (wreck-spread-ring (nums 1 1 1) 0 (nums 1 1 1 1) 0 4 2) {(wreck-spread-ring cells at under under_at perim most) wrong_types})
(assert-error "what is under it too short" (wreck-spread-ring (nums 1 1 1 1) 0 (nums 1 1 1 1) 1 4 2) {(wreck-spread-ring cells at under under_at perim most) wrong_types})
(assert-error "a ring of none" (wreck-spread-ring (nums 1) 0 (nums 1) 0 0 2) {(wreck-spread-ring cells at under under_at perim most) wrong_types})
(assert-error "a wall's square not of the floor" (wreck-spread-floor (nums 1) 0 (nums 0 0 0 0) (nums 0 0 1 0) 1 1 1) {(wreck-spread-floor cells at ring walled ni nj most) wrong_types})
(assert-error "a floor past the end of its cells" (wreck-spread-floor (nums 1) 1 (nums 0 0 0 0) (nums 0 0 0 0) 1 1 1) {(wreck-spread-floor cells at ring walled ni nj most) wrong_types})
(assert-error "fewer cells than their reach" (wreck-unheld (nums 1 1) 1 (nums 0 0) 1) {(wreck-unheld cells at reach most) wrong_types})
