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
(assert-eq "they are all read" 4 mt_natives)
(assert-list-eq "each refuses none and what is of no type of its" '() mt_wrong)

(defun mt-widen (kind n &rest bytes)
	; (mt-widen kind n byte ...) -> (num ...)
	;n samples of the bytes after the first, which is passed over
	(defq out (media-widen (str-alloc (* n +short_size)) (apply (const cat) (map (const char) (cat '(99) bytes))) 1 kind))
	(map! (# (get-short out (* +short_size (!)))) '() 0 n))
(test-cases
	(mt-widen +widen_s8 2 0x01 0xff) '(256 -256)
	(mt-widen +widen_u8 2 0x80 0x7f) '(0 -256)
	(mt-widen +widen_s16 2 0x34 0x12 0xff 0xff) '(0x1234 -1)
	(mt-widen +widen_u16 2 0x00 0x80 0xff 0x7f) '(0 -1)
	(mt-widen +widen_d8 3 0x01 0x02 0xfe) '(256 768 256)
	(mt-widen +widen_d16 2 0x01 0x00 0xff 0xff) '(1 0)
	(mt-widen +widen_s16be 1 0x12 0x34) '(0x1234)
	;the left 256 and 512, the right 768 and -512
	(mt-widen +widen_s8x2 2 1 2 3 0xfe) '(512 0)
	(mt-widen +widen_s16bex2 1 0 4 0 8) '(6))
