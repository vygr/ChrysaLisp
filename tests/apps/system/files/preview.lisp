(report-header "File previews: who shows a file, how big, and the first lines of one")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/system/files/preview.inc")

;the first that is for a file and can show it, those said last after all
(defq fp_kept *file_previewers* fp_kept_last *file_previewers_last*)
(assert-true "there are some, each a test and a maker, and one of any text at the last"
	(and (nempty? fp_kept) (nempty? fp_kept_last) (every (# (every (const lambda-func?) %0)) (cat fp_kept fp_kept_last))))
(setq *file_previewers* (list) *file_previewers_last* (list))
(file-previewer (# (ends-with "t" %0)) (lambda (file w h) (list :any file w h)) :t)
(file-previewer (# (starts-with "bad" %0)) (lambda (file w h) :nil))
(file-previewer (# (ends-with ".txt" %0)) (lambda (file w h) (list :txt file w h)))
(test-cases
	(first (file-preview "a.txt" 10 20)) :txt
	(first (file-preview "bad.txt" 10 20)) :txt
	(first (file-preview "a.cat" 10)) :any
	(file-preview "bad.zzz" 10 20) :nil
	(file-preview "a.zzz" 10 20) :nil)
(assert-list-eq "given the file, and how wide and high" '(:txt "a.txt" 10 20) (file-preview "a.txt" 10 20))
(assert-list-eq "no height is none" '(:any "a.cat" 10 :nil) (file-preview "a.cat" 10))
(setq *file_previewers* fp_kept *file_previewers_last* fp_kept_last)

;a canvas made to fit, in proportion, never bigger nor of no size
(defun fp-fit (w h most_w &optional most_h)
	(. (canvas-fit (.-> (Canvas w h) (:fill +argb_white)) most_w most_h) :pref_size))
(assert-list-eq "a wide one" '(50 25) (fp-fit 100 50 50))
(assert-list-eq "a high one, by its height" '(10 40) (fp-fit 30 120 60 40))
(assert-list-eq "by both, the width first" '(20 20) (fp-fit 200 200 50 20))
(assert-list-eq "one that fits is as it was" '(30 20) (fp-fit 30 20 30 20))
(assert-list-eq "high with no height said is as it was" '(30 120) (fp-fit 30 120 60))
(assert-list-eq "a line stays one" '(10 1) (fp-fit 200 2 10))
(defq fp_same (Canvas 8 8))
(assert-true "one that fits is itself, no copy" (eql fp_same (canvas-fit fp_same 8 8)))

;the lines of a file of text
(defq fp_file (cat "tests/scratch/files_preview_" (str (pii-pid)) ".txt"))
(save "one\ntwo\nthree\nfour" fp_file)
(assert-list-eq "all of them" '("one" "two" "three" "four") (file-lines fp_file))
(assert-list-eq "the first of them" '("one" "two") (file-lines fp_file 2))
(assert-list-eq "no more than there are" '("one" "two" "three" "four") (file-lines fp_file 9))
(assert-true "a file of text is shown, by the one for any" (file-preview fp_file 100 100))
(save "one\x00two" fp_file)
(assert-eq "a file that is not text has none" :nil (file-lines fp_file))
(assert-eq "nor a first" :nil (file-lines fp_file 2))
(pii-remove fp_file)
(assert-eq "nor one not there" :nil (file-lines fp_file 2))
(assert-eq "a picture of no kind the canvas reads is none" :nil (file-picture "README.md" 10 10))
