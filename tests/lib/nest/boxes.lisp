;assures lib/nest/boxes
(report-header "A nest of boxes put in, moved and let go of one at a time")

(import "lib/nest/boxes.inc")

(defq +tb_far (n2d 1000) +tb_one (doubles +double_1 +double_1 +double_1) tb_nest (Nest))

(defun tb-at (x)
	; (tb-at num) -> doubles
	(doubles (n2d x) +double_0 +double_0))

(defun tb-line (from way)
	; (tb-line from way) -> (id ...)
	;the boxes a line along x goes through, from one that sorts
	(defq out (list) row 0 rows (. tb_nest :rows))
	(while (setq row (nest-met rows row from way +tb_far))
		(push out (nest-leaf rows row))
		(++ row))
	(sort out (const -)))
(defun tb-all () (tb-line (tb-at -100) (tb-at 1)))

(assert-list-eq "none in it, none met" '() (tb-all))
(assert-eq "nor a box round them" :nil (. tb_nest :box))
(defq tb_ids (map (lambda (x) (. tb_nest :put (tb-at x) (nums-add (tb-at x) +tb_one))) '(0 10 20 30 40)))
(assert-list-eq "each has a number of its own" '(0 1 2 3 4) tb_ids)
(assert-list-eq "and is met" tb_ids (tb-all))
(assert-list-eq "those past where the line starts" '(3 4) (tb-line (tb-at 25) (tb-at 1)))
(bind '(tb_lo tb_hi) (. tb_nest :box))
(assert-true "the box round them all" (and (every (const =) tb_lo (tb-at 0)) (every (const =) tb_hi (nums-add (tb-at 40) +tb_one))))

;one moved is met where it is and not where it was
(. tb_nest :move 1 (tb-at 200) (nums-add (tb-at 200) +tb_one))
(assert-list-eq "one moved is where it went" '(1) (tb-line (tb-at 100) (tb-at 1)))
(assert-list-eq "and not where it was" '() (tb-line (doubles (const (n2d 10.5)) +double_-9 +double_1/2) (doubles +double_0 +double_1 +double_0)))

;one let go of is not met, and its number is the next one's
(. tb_nest :drop 2)
(assert-list-eq "one let go of is met no more" '(0 1 3 4) (tb-all))
(assert-list-eq "by a line that leans every way neither" '() (tb-line (nums-add (tb-at 20) (const (doubles +double_-1 +double_-1 +double_-1))) +tb_one))
(assert-list-eq "that meets one that is there" '(3) (tb-line (nums-add (tb-at 30) (const (doubles +double_-1 +double_-1 +double_-1))) +tb_one))
(assert-list-eq "nor is it one of them" '(0 1 3 4) (. tb_nest :ids))
(assert-eq "it has no box" :nil (. tb_nest :span 2))
(assert-eq "the next has its number" 2 (. tb_nest :put (tb-at 50) (nums-add (tb-at 50) +tb_one)))
(assert-list-eq "and is met" tb_ids (tb-all))

;moved so often that they are put in order again, all are met still
(times 400
	(defq id (% (!) 5) at (tb-at (% (* (!) 37) 300)))
	(. tb_nest :move id at (nums-add at +tb_one)))
(assert-list-eq "moved many times over, all are met" tb_ids (tb-all))
(assert-eq "one row a box and one a pair" (dec (* 2 (length tb_ids))) (nest-length (. tb_nest :rows)))

;a box as singles is no smaller than it was
(defq tb_box (const (doubles (n2d 0.1) (n2d -0.1) (n2d 1000000.7) (n2d 0.3) (n2d -0.05) (n2d 1000001.1))) tb_single (nums-convert (nest-singles tb_box) (doubles)))
(assert-true "a box as singles holds what it was" (and (some! (const <=) (list tb_single tb_box) :t 0 3) (some! (const >=) (list tb_single tb_box) :t 3 6)))

;the last of them let go of, there is none for any line
(each (# (. tb_nest :drop %0)) tb_ids)
(assert-list-eq "all let go of, none are met" '() (cat (tb-all) (tb-line (tb-at 0) +tb_one)))
(assert-eq "and there is no box round them" :nil (. tb_nest :box))
