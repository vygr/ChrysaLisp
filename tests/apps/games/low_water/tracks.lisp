;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(report-header "Low Water: the score's files, read a block at a time")

(import "apps/games/low_water/tracks.inc")

(defun near? (a b)
	;as good as the same, of samples of 16 bits
	(every (# (< (reduce (# (max %0 (abs %1))) (nums-sub %0 %1) +double_0) +double_1)) a b))

(defq size 288000 track (track-open "under") again (track-open "under"))
(assert-true "a file that is there" track)
(assert-eq "one that is not" :nil (track-open "no_such"))
(assert-eq "silence of one that is not" :nil (track-block :nil 0 size :t))

(defq start (track-block track 0 size :t) next (track-block track +score_block size :t))
(assert-list-eq "a block a side" (list +score_block +score_block) (map (const length) start))
(assert-true "of something" (> (nums-dot (first start) (first start)) +double_1))

;read from elsewhere it is as if come to from before
(defq at (* 100 +score_block) there :nil)
(times 101 (setq there (track-block track (* (!) +score_block) size :t)))
(assert-true "the same come to and gone to" (near? there (track-block again at size :t)))
(assert-true "and from between two frames"
	(near? (map (# (slice %0 100 200)) there) (map (# (slice %0 0 100)) (track-block again (+ at 100) size :t))))

;round the end to the start
(defq over (track-block track (- size 500) size :t))
(assert-true "the end, then the start" (near? (map (# (slice %0 500 -1)) over) (map (# (slice %0 0 (- +score_block 500))) start)))
(defq step (lambda (x i) (abs (- (elem-get x i) (elem-get x (dec i))))))
;no step there greater than there is elsewhere in the block
(assert-true "with no seam" (every (lambda (x)
	(<= (step x 500) (reduce (const max) (map! (# (step x (+ 501 (!)))) '() 0 600)))) over))

;or the once
(defq ended (track-block track (- size 500) size :nil))
(assert-true "the end the same" (near? (map (# (slice %0 0 500)) over) (map (# (slice %0 0 500)) ended)))
(assert-true "then silence" (near? (map (# (slice %0 500 -1)) ended) (map (lambda (&ignore) (silence (- +score_block 500))) '(0 0))))
(assert-true "nothing past it" (near? (track-block track (* 2 size) size :nil) (list (silence +score_block) (silence +score_block))))

;every file of the score is there, and as long as it is said to be: read
;to its last sample, not silence made up
(bind '(sets layers pieces) (list +score_sets +score_layers +score_pieces))
(defq files (cat (list '("bed_0" 480000) '("bed_1" 480000) '("bed_2" 480000) '("bed_3" 480000) '("bed_5" 480000) '("bed_6" 480000)
			'("bed_7" 480000) '("under" 288000) '("core_boss" 921600))
		(map (lambda ((key length)) (list (slice (str key) 1 -1) length)) pieces)
		(reduce (lambda (out (name bar bars)) (cat out (map (# (list (cat name "_" %0) (* bar bars))) layers))) sets (list))))
(assert-eq "files" 25 (length files))
(each (lambda ((name length))
		(defq track (track-open name))
		(assert-eq name :t (and track (>= (* 1152 (. (get :reel track) :find :frames)) (+ length 1105))
			(< (* 1152 (. (get :reel track) :find :frames)) (+ length 1105 (* 3 1152))))))
	files)
