(report-header "A loop of a recording: where its second head is, and one that is silent or not there")

(import "lib/media/loop.inc")

;a second and a half of two channels of 16 bits at 8000, made here
(defq lp_file "tests/scratch/test_loop_made.wav" lp_bytes (* 12000 2 2))
(save (cat "RIFF" (char (+ 36 lp_bytes) 4) "WAVEfmt " (char 16 4) (char 1 2) (char 2 2) (char 8000 4)
		(char (* 8000 2 2) 4) (char 4 2) (char 16 2) "data" (char lp_bytes 4) (pad "" lp_bytes "\x00")) lp_file)
(defq lp_loop (Loop lp_file))
(assert-eq "its heads are half of it apart, in seconds" (const (n2d 0.75)) (get :half lp_loop))
(. lp_loop :close)
(pii-remove lp_file)

(defq lp_loop (Loop "tests/scratch/test_loop_not_there.wav"))
(assert-list-eq "one not there has no sound and no length" (list :nil +double_0) (list (get :sound lp_loop) (get :half lp_loop)))
;silent from the start, nothing is said to the service, but time goes on
(. lp_loop :feed +double_0 +double_1 +double_0 +double_1/2)
(defun lp-now () (list (if (get :loud lp_loop) :t) (get :voices lp_loop)))
(defq lp_heads (map (# (/ (n2q (n2i (+ (* (get %0 lp_loop) (const (n2d 1000))) +double_1/2))) 1000.0)) '(:wobble_at :heads_at)) lp_quiet (lp-now))
(. lp_loop :feed +double_1 +double_1 +double_1/2 +double_1/2)
(assert-list-eq "fed silence it is not loud, and has no voices, its wobble and its heads go on, and loud, with no sound to play it is only told so"
	'((:nil (:nil :nil :nil)) (2.2 0.7) (:t (:nil :nil :nil))) (list lp_quiet lp_heads (lp-now)))
(. (. lp_loop :close) :close)
(assert-list-eq "closed, and again, it is quiet" '(:nil (:nil :nil :nil)) (lp-now))
