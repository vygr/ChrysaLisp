(report-header "Reels: a kind by the end of a name, its packets and codec, and rates held as floats")

(import "lib/media/reel.inc")

;a kind of this test's own: a packet is a line of the stream, a frame its
;letters times the scale. Of no lines it is a reel of no frames
(defq rl_closed 0)
(defun rl-open (stream few)
	; (rl-open stream few) -> :nil | reel
	(defq all_lines (list))
	(lines! (lambda (line) (push all_lines line) :nil) stream)
	(unless (eql (first all_lines) "bad")
		(scatter (Emap) :frames (if few (min 1 (length all_lines)) (length all_lines)) :partial few :packets all_lines)))
(defun rl-kind (ext open)
	(reel-kind ext open
		(lambda (reel n) (elem-get (. reel :find :packets) n))
		(lambda (reel scale) (if (<= scale 2) (scatter (Emap) :reel reel :scale scale)))
		(lambda (codec n) (* (. codec :find :scale) (length (reel-packet (. codec :find :reel) n))))
		(lambda (codec) (setq rl_closed (inc rl_closed)) :nil)))
(rl-kind ".rla" (const rl-open))
(rl-kind ".rlb" (lambda (stream few) (scatter (rl-open stream few) :mark 2)))

(defq rl_reel (reel-open "a/b/film.rla" (string-stream "one\nthree\n")))
(assert-list-eq "opened by its name, from a stream" '(2 :nil) (list (. rl_reel :find :frames) (. rl_reel :find :mark)))
(assert-eq "another kind by another" 2 (. (reel-open "film.rlb" (string-stream "one\n")) :find :mark))
(assert-eq "its packets" "three" (reel-packet rl_reel 1))
(assert-list-eq "only its start, if that is all that is wanted" '(1 :t) (progn
	(defq some_reel (reel-open "film.rla" (string-stream "one\nthree\n") :t))
	(list (. some_reel :find :frames) (. some_reel :find :partial))))
(assert-list-eq "a name of no kind, a kind that says no, one of no frames" '(:nil :nil :nil)
	(list (reel-open "film.rlc" (string-stream "one\n")) (reel-open "film.rla" (string-stream "bad\n")) (reel-open "film.rla" (string-stream ""))))

(defq rl_codec (reel-codec rl_reel))
(assert-eq "a codec, of its own size if none is said" 5 (reel-frame rl_codec 1))
(assert-eq "and of a scale" 10 (reel-frame (reel-codec rl_reel 2) 1))
(assert-eq "one it can not make" :nil (reel-codec rl_reel 4))
(assert-eq "a kind that can not change its scale" :nil (reel-rescale rl_codec 2))
(. rl_codec :insert :rescale (lambda (codec scale) (. codec :insert :scale scale)))
(assert-eq "and one that can" 6 (reel-frame (reel-rescale rl_codec 2) 0))
(reel-close rl_codec)
(assert-eq "it is closed by its kind" 1 rl_closed)

;the same end again is the kind in the place of the one before
(defq rl_count (length *reel_kinds*))
(rl-kind ".rla" (lambda (stream few) (scatter (rl-open stream few) :mark 3)))
(assert-list-eq "a kind replaced" (list rl_count 3) (list (length *reel_kinds*) (. (reel-open "film.rla" (string-stream "one\n")) :find :mark)))

;IEEE 754, high byte first, of 4 bytes and of 8
(assert-list-eq "44100, 1, 1.5 and 0.5 of 4 bytes, whole" '(44100 1 1 0)
	(map (# (reel-whole (hex-decode %0) 0 4)) '("472C4400" "3F800000" "3FC00000" "3F000000")))
(assert-list-eq "44100, 1, 48000.5 and 0 of 8" '(44100 1 48000 0)
	(map (# (reel-whole (hex-decode %0) 0 8)) '("40E5888000000000" "3FF0000000000000" "40E7701000000000" "0000000000000000")))
(assert-eq "from further on" 8000 (reel-whole (hex-decode "FFFFFF45FA0000") 3 4))

(defun rl-ints (pcm) (map (# (map (const n2i) %0)) pcm))
(assert-list-eq "one channel is both" '((1 -2 3) (1 -2 3)) (rl-ints (reel-pcm (list (nums 1 -2 3)))))
(assert-list-eq "the first two of three, twice as loud" '((2 4) (-6 8)) (rl-ints (reel-pcm (list (nums 1 2) (nums -3 4) (nums 5 6)) +double_2)))
