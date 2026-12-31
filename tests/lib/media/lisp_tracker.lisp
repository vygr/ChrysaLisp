(report-header "The trackers' natives: what each refuses, and a sample of each kind made 16 bit")
(import "lib/media/mod.inc")
(import "lib/text/charclass.inc")

;the mixer is tested by tracker, the unpacking of IT by its own films, the
;spectrum by spectrum, beside this
(defun mt-refuses (file)
	; (mt-refuses file) -> (natives wrong)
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
(bind '(mt_natives mt_wrong) (mt-refuses "lib/media/lisp_tracker.vp"))
(assert-list-eq "they are all read, and each refuses none and what is of no type of its" '(4 ()) (list mt_natives mt_wrong))

(defun mt-widen-from (from kind n &rest bytes)
	; (mt-widen-from from kind n byte ...) -> (num ...)
	;n samples of the bytes after so many, which are passed over
	(defq out (media-widen (str-alloc (* n +short_size)) (cat (pad "" from "c") (apply (const cat) (map (const char) bytes))) from kind))
	(map! (# (get-short out (* +short_size (!)))) '() 0 n))
(defun mt-widen (&rest args) (apply mt-widen-from (cat '(1) args)))
(test-cases
	(mt-widen +widen_s8 2 0x01 0xff) '(256 -256)
	(mt-widen +widen_u8 2 0x80 0x7f) '(0 -256)
	(mt-widen +widen_s16 2 0x34 0x12 0xff 0xff) '(0x1234 -1)
	;from an even place, as the rest are from an odd, a load of 16 bits is of an even address
	(mt-widen-from 0 +widen_s16 2 0x34 0x12 0xff 0xff) '(0x1234 -1)
	(mt-widen +widen_u16 2 0x00 0x80 0xff 0x7f) '(0 -1)
	(mt-widen +widen_d8 3 0x01 0x02 0xfe) '(256 768 256)
	(mt-widen +widen_d16 2 0x01 0x00 0xff 0xff) '(1 0)
	(mt-widen +widen_s16be 1 0x12 0x34) '(0x1234)
	;the left 256 and 512, the right 768 and -512
	(mt-widen +widen_s8x2 2 1 2 3 0xfe) '(512 0)
	(mt-widen +widen_s16bex2 1 0 4 0 8) '(6))
