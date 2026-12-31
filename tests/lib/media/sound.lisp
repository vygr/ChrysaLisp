(report-header "Sound: a file's kind by its name, what it is, how long, and its samples")
(import "lib/media/sound.inc")

;a format of this module's own: a file is its rate, channels, bits and how
;many bytes of samples
(defq sd_file "tests/scratch/sound_info.sdt" sd_bad "tests/scratch/sound_info_bad.sdt" sd_none '(-1 -1 -1 -1))
(defun sd-info (stream)
	; (sd-info stream) -> (rate channels bits byte_count)
	(defq head (read-blk stream (* 4 +int_size)))
	(if (= (length head) (* 4 +int_size)) (map! (# (code head +int_size (* (!) +int_size))) '() 0 4) sd_none))
(sound-loader ".sdt" sd-info :nil :nil)

(assert-list-eq "a file's format, by the end of its name, and none for one not known" '(".sdt" :nil) (list (first (sound-loader-of sd_file)) (sound-loader-of "tests/scratch/a.sdt.txt")))
(save (apply (const cat) (map (# (char %0 +int_size)) '(8000 2 16 160000))) sd_file)
(save "short" sd_bad)
(assert-list-eq "what it is, and how long, 160000 bytes at 32000 a second" '((8000 2 16 160000) 5) (list (sound-info sd_file) (sound-seconds sd_file)))
(assert-list-eq "one that is not of its format, one that is not there, one of a format not known, and none has any length" '(:nil :nil :nil 0)
	(list (sound-info sd_bad) (sound-info "tests/scratch/sound_info_none.sdt") (sound-info "tests/lib/media/sound.lisp") (sound-seconds sd_bad)))
(assert-list-eq "the samples, signed, low byte first" '(0x1234 -1 -32768 32767)
	(map! (# (sound-sample "\x34\x12\xff\xff\x00\x80\xff\x7f" (!))) '() 0 4))
(each (const pii-remove) (list sd_file sd_bad))
