(report-header "Sound's natives: what each refuses, and the plain ones' answers")
(import "lib/consts/numbers.inc")
(import "lib/text/charclass.inc")

;the sums of the decoders are tested by the decoders, aac, ac3, flac, mp3,
;sbr and ps beside this
(defun ml-refuses (file)
	; (ml-refuses file) -> (natives wrong)
	;each native's error, as the source has it, "(media-x a b)", is what it
	;says of no arguments and of as many as it has, none of them of its type.
	;How many there are, and those that did not say so
	(defq natives 0 wrong (list))
	(lines! (lambda (line)
			(when (defq at (found? line "repl_error '(:r1 \q("))
				(defq form (second (split line "\q")) words (split form (const (char-class " ()")))
					native (ffi (cat "lib/media/" (join (split (first words) "-") "_"))))
				(++ natives)
				(each (lambda (args)
						(unless (catch (progn (eval (cat (list native) args)) :nil)
								(found? (str %0) (cat form " wrong_types")))
							(push wrong form)))
					(list (list) (fill (list) (dec (length words)) :none))))
			:nil)
		(file-stream file))
	(list natives wrong))
(bind '(ml_natives ml_wrong) (ml-refuses "lib/media/lisp.vp"))
(assert-list-eq "they are all read, and each refuses none and what is of no type of its" '(:t ()) (list (> ml_natives 25) ml_wrong))

(defun ml-d (&rest vals) (apply (const doubles) (map (const n2d) vals)))

;5 and 2 on the left, 2 and -4 on the right: the side is 3 and 6, the mid 3 and -1
(defq ml_stereo (ffi "lib/media/media_flac_stereo"))
(defun ml-both (a b mode) (ml_stereo a b mode) (list a b))
(test-cases
	(ml-both (nums 5 2) (nums 3 6) 8) (list (nums 5 2) (nums 2 -4))
	(ml-both (nums 3 6) (nums 2 -4) 9) (list (nums 5 2) (nums 2 -4))
	(ml-both (nums 3 -1) (nums 3 6) 10) (list (nums 5 2) (nums 2 -4)))
(assert-list-eq "nums made doubles, by a scale, and a column of rows" (list (ml-d 6 -4 0) (ml-d 2 4))
	(list ((ffi "lib/media/media_flac_ints") (ml-d 0 0 0) (nums 3 -2 0) +double_2) ((ffi "lib/media/media_gather") (ml-d 0 0) (list (ml-d 1 2) (ml-d 3 4)) 1)))
(assert-eq "samples to 16 bits, a frame at a time from the second, held to what fits"
	(apply (const cat) (map (# (char %0 +short_size)) '(2 -3 32767 -32768)))
	((ffi "lib/media/media_s16") (str-alloc 8) (list (ml-d 9 2 40000) (ml-d 9 -3 -40000)) 1))
