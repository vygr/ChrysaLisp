(report-header "AHX: a file made byte by byte, its steps and instruments, and a note's period and step")

(import "lib/media/ahx.inc")
(import "./made.inc")

;the parts of a byte and of 32 bits that are signed
(assert-list-eq "a byte" '(-128 127 -1 0) (map (const ahx-s8) '(0x80 0x7f 0x1ff 0x100)))
(assert-list-eq "32 bits" '(-2147483648 2147483647 -1 0) (map (const ahx-s32) '(0x80000000 0x7fffffff 0xffffffff 0x100000000)))
(assert-list-eq "a filter's value, 16 bits of it a part of 1, held to a byte's" (list (<< 127 16) (* -128 65536) 0x12345 -0x12345)
	(map (const ahx-clip) (list (<< 200 16) (* -200 65536) 0x12345 -0x12345)))

;names one after another
(assert-list-eq "a name and where the next is" '("one" 4) (ahx-text "one\x00two\x00" 0))
(assert-list-eq "the last, with no 0 after it" '("two" 8) (ahx-text "one\x00two" 4))
(assert-list-eq "past the end" '("" 9) (ahx-text "one\x00two" 9))

;a song of 4 rows a track, two tracks, two positions and one instrument
(defun ae-file (magic version first_none restart)
	; (ae-file magic version first_none restart) -> str
	(defq body (cat
			;the positions, a track and a transpose of each of 4 voices
			(made-bytes '(0 0 1 -2 0 0 1 3  1 0 1 0 1 0 1 0))
			(if first_none "" (made-text "" 12))
			;a note of 6 bits, an instrument of 6, an effect of 4, its number
			(made-bytes '(0x04 0x1c 0x40  0xf2 0x0f 0x03  0 0 0  0 0 0))
			;its volume, filter and wave, envelope, cut, vibrato, square and
			;filter, how fast its list is and how long
			(made-bytes '(64 0x1d 1 2 3 4 5 6 7 0 0 0 0x85 9 0xb7 11 32 63 1 0x7f 2 1))
			;a line, no effects, a waveform of 3 bits, fixed, a note of 6
			(made-bytes '(0x01 0xd9 0 0)))
		at 14)
	(cat magic (char version) (char-be (+ at (length body)) 2) (char (logior (if first_none 0x80 0) 0x20)) (char 2)
		(char-be restart 2) (made-bytes '(4 1 1 0)) body "title\x00bass\x00"))

(defq ae_song (ahx-read (ae-file "THX" 1 :nil 1)))
(assert-list-eq "its kind, name, channels and restart" '("AHX" "title" 4 1) (map (# (. ae_song :find %0)) '(:kind :title :channels :restart)))
(assert-eq "twice 50 frames a second" 2 (. ae_song :find :mult))
(assert-list-eq "a position's tracks and transposes" '((0 1 0 1) (0 -2 0 3)) (first (. ae_song :find :positions)))
(assert-list-eq "a step, its instrument across two bytes" '(1 1 12 0x40 0 0) (slice (second (. ae_song :find :tracks)) 0 6))
(assert-list-eq "and one of the highest note" '(60 32 15 3 0 0) (slice (second (. ae_song :find :tracks)) 6 12))
(assert-list-eq "shown as a tracker's, C-1 is 13, and the track of none" (list (list 13 1 +no_volume 12 0x40) (list 0 0 +no_volume 0 0))
	(list (made-cells (first (. ae_song :find :patterns)) 0 1 4) (made-cells (first (. ae_song :find :patterns)) 0 0 4)))
(assert-list-eq "a first track that is not in the file is of nothing" (str (. ae_song :find :tracks))
	(. (ahx-read (ae-file "THX" 1 :t 1)) :find :tracks))
(defq ae_ins (second (. ae_song :find :instruments)))
(assert-list-eq "its instrument" '("bass" 64 5 0x23 5 0x3f) (map (# (. ae_ins :find %0)) '(:name :volume :wave_length :filter_speed :filter_lower :filter_upper)))
(assert-list-eq "its envelope" '(1 2 3 4 5 6 7) (. ae_ins :find :env))
(assert-list-eq "its cut, let go of, and its vibrato" '(3 :t 7 11) (list (. ae_ins :find :hard_cut_frames)
	(if (. ae_ins :find :hard_cut_release) :t) (. ae_ins :find :vib_depth) (. ae_ins :find :vib_speed)))
(assert-list-eq "a line of its list, note, waveform and fixed" '(25 3 1) (slice (first (. ae_ins :find :plist)) 0 3))
(assert-eq "a restart past the end is the last" 1 (. (ahx-read (ae-file "THX" 1 :nil 9)) :find :restart))
(assert-list-eq "what is not one" '(:nil :nil :nil) (list (ahx-read "") (ahx-read (ae-file "THY" 1 :nil 0)) (ahx-read (ae-file "THX" 2 :nil 0))))

;the Amiga's periods, C-1 is 3424 here and B-5 113
(defq ae_voice (ahx-voice 0 128))
(assert-list-eq "a note fixed, and one past the last" '(3424 1712 113 113) (map (# (ahx-period ae_voice %0 :t)) '(1 13 60 99)))
(scatter ae_voice :track_period 13 :transpose 12)
(assert-eq "on the track's note and its transpose, 1 no further" 856 (ahx-period ae_voice 1 :nil))
(. ae_voice :insert :vib_period -6)
(assert-eq "with its vibrato" 850 (ahx-period ae_voice 1 :nil))

;the clock of a PAL Amiga is 3546895 a second, over the period and the rate
(assert-eq "a step a frame, of 16.16" (/ (* 3546895 65536) (* 428 44100)) (ahx-delta (scatter (Emap) :rate 44100) 428))
(assert-eq "never none" 1 (ahx-delta (scatter (Emap) :rate 1000000000000) 3424))

;the replayer's pi is a float, so the sine of its quarter turn is a hair
;under 1, and what is cut to a whole number is 254
(bind '(ae_left ae_right) (ahx-pans))
(assert-list-eq "hard left, the middle, hard right" '((254 0) (180 180) (0 254)) (map (# (list (elem-get ae_left %0) (elem-get ae_right %0))) '(0 128 255)))
(defq ae_long (ahx-repeat "\x01\xff"))
(assert-list-eq "a waveform again and again, to 640 of 16 bits" '(1280 256 -256 256 -256) (cat (list (length ae_long)) (map (# (get-short ae_long %0)) '(0 2 1276 1278))))
