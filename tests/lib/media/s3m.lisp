(report-header "S3M: a file made byte by byte, its samples, its packed cells, its channels and its head")

(import "lib/media/s3m.inc")
(import "./made.inc")

;by the document of Scream Tracker 3.20. Two samples at 144 and 224, the
;first's bytes at 304, patterns at 320 and 368, each a multiple of 16
(defun sm-sample (kind from flags bytes_n loop_from loop_to vol speed name)
	; (sm-sample kind from flags bytes_n loop_from loop_to vol speed name) -> str of 80
	(cat (char kind) (made-text "FILE" 12) (char 0) (char (/ from 16) 2)
		(char bytes_n 4) (char loop_from 4) (char loop_to 4)
		(made-bytes (list vol 0 0 flags)) (char speed 4) (made-text "" 12) (made-text name 28) "SCRS"))
(defun sm-pattern (vals)
	; (sm-pattern vals) -> str, how long it is, then it
	(cat (char (+ 2 (length vals)) 2) (made-bytes vals)))
(defun sm-file (&optional sign_kind global mix version)
	; (sm-file [sign_kind global mix version]) -> str
	(setd sign_kind 2 global 50 mix 0xb0 version 0x1320)
	(defq out (cat (made-text "a song" 28) (made-bytes '(0x1a 16 0 0)) (char 4 2) (char 2 2) (char 2 2)
		(char 0x40 2) (char version 2) (char sign_kind 2) "SCRM" (made-bytes (list global 3 140 mix 0 252)) (made-text "" 10)
		;channels 1 left, 2 right and 3 left, the rest not there
		(made-bytes (cat '(0 8 1) (map! (# 255) '() 0 29)))
		(made-bytes '(1 254 0 255)) (char 9 2) (char 14 2) (char 20 2) (char 23 2)
		;channel 2's pan is its own
		(made-bytes (cat '(0 0x2f 0) (map! (# 0) '() 0 29)))))
	(setq out (made-text out 144)
		out (cat out (sm-sample 1 304 1 6 1 5 70 16726 "loops") (sm-sample 2 0 0 6 0 0 64 8363 "adlib"))
		out (made-text (cat out "\x00\x80\xff\x81\x7f\x40") 320)
		;row 0: channel 1 all, C-5 sample 1 volume 32 A06, channel 3 a cut,
		;channel 5 which is not one. Row 1: channel 2 a volume. Row 2: channel 1 an effect
		out (made-text (cat out (sm-pattern '(0xe0 0x50 1 32 1 6 0x22 254 0 0xe4 0x51 9 9 9 9 0
			0x41 64 0 0x80 4 0x12 0))) 368))
	(cat out (sm-pattern '(0 0 0x20 0xff 7 0))))

(defq sm_song (s3m-read (sm-file)))
(assert-list-eq "its name, orders and channels" '("a song" (1 254 0 255) 3)
	(list (. sm_song :find :title) (. sm_song :find :orders) (. sm_song :find :channels)))
(assert-list-eq "speed, tempo and volume of its start" '(3 140 50)
	(list (. sm_song :find :speed) (. sm_song :find :tempo) (. sm_song :find :global)))
(assert-list-eq "left, its own of the table, left" '(0x30 0xf0 0x30) (. sm_song :find :pans))
(assert-list-eq "two patterns of 64 rows" '(64 64) (. sm_song :find :rows))
(assert-eq "slides each tick" :t (if (. sm_song :find :fast) :t))

(bind '(sm_loops sm_adlib) (. sm_song :find :samples))
(assert-list-eq "a sample's name, length, speed, and a volume held to 64" '("loops" 6 16726 64)
	(list (. sm_loops :find :name) (. sm_loops :find :length) (. sm_loops :find :c2spd) (. sm_loops :find :volume)))
(assert-list-eq "its loop" '(1 5) (list (. sm_loops :find :loop_start) (. sm_loops :find :loop_end)))
(assert-list-eq "bytes from 0 to 255 are about 128" '(-32768 0 32512 256 -256 -16384) (made-samples sm_loops))
(assert-list-eq "in a file of signed ones they are as they are" '(0 -32768 -256 -32512 32512 16384)
	(made-samples (first (. (s3m-read (sm-file 1)) :find :samples))))
(assert-eq "bare, none are had" "" (. (first (. (s3m-read (sm-file) :t) :find :samples)) :find :data))
(assert-list-eq "an Adlib's has a name and no sound" '("adlib" 0) (list (. sm_adlib :find :name) (. sm_adlib :find :length)))

(bind '(sm_cells sm_other) (. sm_song :find :patterns))
(assert-list-eq "a cell of all, C-5 is note 61" '(61 1 32 1 6) (made-cells sm_cells 0 0 3))
(assert-list-eq "a cut" (list +note_cut 0 +no_volume 0 0) (made-cells sm_cells 0 2 3))
(assert-list-eq "a volume alone" '(0 0 64 0 0) (made-cells sm_cells 1 1 3))
(assert-list-eq "an effect alone" (list 0 0 +no_volume 4 0x12) (made-cells sm_cells 2 0 3))
(assert-list-eq "one of a channel not there is left out, whole" (list 0 0 +no_volume 0 0) (made-cells sm_cells 0 1 3))
(assert-list-eq "no note but a sample, two rows on" (list 0 7 +no_volume 0 0) (made-cells sm_other 2 0 3))
(assert-list-eq "a pattern that is not in the file is of nothing" (list 0 0 +no_volume 0 0) (made-cells (s3m-pattern "" 100 2) 63 1 2))

;the volume at the start, 0 of an old tracker is one not said
(assert-list-eq "a volume of 0 is 0, but of one before 3.20 all of it" '(0 64)
	(map (# (. (s3m-read (sm-file 2 0 0xb0 %0)) :find :global)) '(0x1320 0x1301)))
(assert-list-eq "mixed to one, every channel is in the middle but one that says" '(128 0xf0 128) (. (s3m-read (sm-file 2 50 0x30)) :find :pans))

(assert-list-eq "what is not one" '(:nil :nil :nil :nil) (list (s3m-read "") (s3m-read (slice (sm-file) 0 95))
	(s3m-read (cat (slice (sm-file) 0 44) "SCRN" (slice (sm-file) 48 -1))) (s3m-read (sm-file 3))))
(assert-eq "cut short in its samples it is what is there" 3 (. (first (. (s3m-read (slice (sm-file) 0 307)) :find :samples)) :find :length))
