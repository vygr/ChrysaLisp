(report-header "XM: a file made byte by byte, its cells packed and not, its instruments, envelopes and samples")

(import "lib/media/xm.inc")
(import "./made.inc")

(defun xe-pattern (rows vals)
	; (xe-pattern rows vals) -> str
	(cat (char 9 4) (char 0) (char rows 2) (char (length vals) 2) (made-bytes vals)))
(defun xe-sample (bytes_n loop_from loop_n vol fine kind pan relative name)
	; (xe-sample bytes_n loop_from loop_n vol fine kind pan relative name) -> str of 40
	(cat (char bytes_n 4) (char loop_from 4) (char loop_n 4) (made-bytes (list vol fine kind pan relative 0)) (made-text name 22)))
(defun xe-file (&optional version flags tracker)
	; (xe-file [version flags tracker]) -> str
	(setd version 0x104 flags 1 tracker "FastTracker v2.00")
	(cat "Extended Module: " (made-text "a song" 20) (char 0x1a) (made-text tracker 20) (char version 2)
		(char 276 4) (char 3 2) (char 1 2) (char 2 2) (char 2 2) (char 2 2) (char flags 2) (char 4 2) (char 130 2)
		;the second order is past the last pattern
		(made-text (made-bytes '(1 9 0)) 256)
		;4 cells: not packed; all packed; a key off alone; an effect of no meaning, I
		(xe-pattern 2 '(49 1 0x20 15 6 0x9f 96 2 0x50 1 7 0x81 97 0x98 18 5))
		(xe-pattern 1 '())
		;an instrument of two samples, its header 263 bytes
		(char 263 4) (made-text "two" 22) (char 0) (char 2 2) (char 40 4)
		(made-bytes (map! (# (if (< (!) 48) 0 (if (< (!) 60) 1 5))) '() 0 96))
		(made-text (cat (char 0 2) (char 64 2) (char 10 2) (char 32 2) (char 20 2) (char 0 2)) 48)
		(made-text (cat (char 0 2) (char 32 2)) 48)
		;how many points of each, then the sustain and the loop of each, the
		;flags of each, the vibrato, and the fade
		(made-bytes '(3 1 1 0 2 0 0 0 7 0 2 3 4 5)) (char 0x100 2) (made-text "" 22)
		(xe-sample 4 1 2 64 -128 1 128 -12 "eight") (xe-sample 6 0 6 80 127 (+ 16 2) 255 12 "sixteen")
		(made-bytes '(10 10 -20 -1)) (char 1000 2) (char -2000 2) (char 1 2)
		;one of no samples
		(char 33 4) (made-text "none" 22) (char 0) (char 0 2) (char 40 4)))

(defq xe_song (xm-read (xe-file)))
(assert-list-eq "its name, channels, where it goes back to" '("a song" 2 1)
	(list (. xe_song :find :title) (. xe_song :find :channels) (. xe_song :find :restart)))
(assert-list-eq "its speed, tempo and pitch" '(4 130 :linear) (list (. xe_song :find :speed) (. xe_song :find :tempo) (. xe_song :find :pitch)))
(assert-list-eq "an order past the last is a pattern of nothing after them" '((1 2 0) (2 1 64))
	(list (. xe_song :find :orders) (. xe_song :find :rows)))

(defq xe_cells (first (. xe_song :find :patterns)))
(assert-list-eq "a cell not packed" '(49 1 0x20 15 6) (made-cells xe_cells 0 0 2))
(assert-list-eq "one packed with all five" '(96 2 0x50 1 7) (made-cells xe_cells 0 1 2))
(assert-list-eq "a key off, and the rest not there" (list +note_off 0 0 0 0) (made-cells xe_cells 1 0 2))
(assert-list-eq "an effect that means nothing is none" '(0 0 0 0 0) (made-cells xe_cells 1 1 2))
(bind '(xe_rows xe_none xe_next) (xm-pattern (xe-pattern 0 '()) 0 1))
(assert-list-eq "no rows said are 256, and the next is past its head" '(256 9) (list xe_rows xe_next))

(bind '(xe_two xe_bare) (. xe_song :find :instruments))
(assert-list-eq "a key's sample, and none of one there is not" '(0 1 -1)
	(map (# (elem-get (. xe_two :find :map) %0)) '(47 48 60)))
(defq xe_vol (. xe_two :find :volume) xe_pan (. xe_two :find :pan))
(assert-list-eq "an envelope's points, sustain and loop" '((0 64) (10 32) (20 0) 1 (0 2))
	(cat (. xe_vol :find :points) (list (. xe_vol :find :sustain) (. xe_vol :find :loop))))
(assert-list-eq "one that is off, on" '(:nil :t) (map (# (if (. %0 :find :on) :t)) (list xe_pan xe_vol)))
(assert-list-eq "its vibrato" '(2 3 4 5) (map (# (. xe_two :find %0)) '(:vib_wave :vib_sweep :vib_depth :vib_rate)))
(assert-list-eq "one of no samples has a name, and no key plays" '("none" -1 -1)
	(list (. xe_bare :find :name) (. xe_bare :find :first) (reduce (const max) (. xe_bare :find :map) -1)))

(bind '(xe_eight xe_wide) (. xe_song :find :samples))
(assert-list-eq "8 bits are each the change from the last" (map (# (* %0 256)) '(10 20 0 -1)) (made-samples xe_eight))
(assert-list-eq "and 16" '(1000 -1000 -999) (made-samples xe_wide))
(assert-list-eq "a loop on, in frames" '(1 3 :nil) (list (. xe_eight :find :loop_start) (. xe_eight :find :loop_end)
	(if (. xe_eight :find :pingpong) :t)))
(assert-list-eq "one back and forth, its bytes made frames" '(0 3 :t) (list (. xe_wide :find :loop_start) (. xe_wide :find :loop_end)
	(if (. xe_wide :find :pingpong) :t)))
(assert-list-eq "tunings below 0 and above" '((-128 -12) (127 12)) (map (# (list (. %0 :find :finetune) (. %0 :find :relative))) (list xe_eight xe_wide)))
(assert-list-eq "a volume is held to 64" '(64 64) (map (# (. %0 :find :volume)) (list xe_eight xe_wide)))

(assert-eq "with its flag clear its periods are the Amiga's" :amiga (. (xm-read (xe-file 0x104 0)) :find :pitch))
(assert-list-eq "FastTracker's own bugs are for its own songs" '(:t :nil)
	(map (# (if (. (xm-read (xe-file 0x104 1 %0)) :find :ft2bugs) :t)) '("FastTracker v2.00" "MadTracker 2")))
(assert-list-eq "what is not one, and one of an older kind" '(:nil :nil :nil)
	(list (xm-read "") (xm-read (cat "x" (xe-file))) (xm-read (xe-file 0x103))))
(assert-true "cut short after its head it still is one" (xm-read (slice (xe-file) 0 400)))
