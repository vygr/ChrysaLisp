(report-header "MED: a file made byte by byte, its cells, its samples and what each tracker's tempo is")

(import "lib/media/med.inc")
(import "./made.inc")

;the song's head is at 52 and is 788 bytes, then the tables of where the
;blocks and the samples are, and them. High byte first, the Amiga's
(defun me-file (id tempo flags flags2)
	; (me-file id tempo flags flags2) -> str
	(defq song 52 tables (+ song 788) block_at (+ tables 12) wide? (nql id "MMD0")
		cells (if wide?
			;a note, its sample, its command and its number
			(made-bytes '(25 2 0x0c 0x40  0 0 0 0  100 1 0x0f 0xff  1 0 1 2))
			;the sample's top two bits are the note's byte's
			(made-bytes '(0x99 0x2c 0x40  0 0 0  0x59 0x1f 0xff  1 1 2)))
		block (cat (if wide? (cat (char-be 2 2) (char-be 1 2) (char-be 0 4)) (made-bytes '(2 1))) cells)
		sample_at (+ block_at 40))
	(made-text (cat id (char-be 0 4) (char-be song 4) (char-be 0 4) (char-be tables 4) (char-be 0 4) (char-be (+ tables 4) 4)
			(made-text "" 24)
			;the first sample loops from its second word for two, volume 40, 2 down
			(char-be 1 2) (char-be 2 2) (made-bytes '(0 0 40 -2)) (made-text "" (* 62 8))
			(char-be 1 2) (char-be 3 2) (made-text (made-bytes '(0 0 0)) 256)
			(char-be tempo 2) (made-bytes (list 0 flags flags2 5)) (made-bytes '(64 32)) (made-text "" 14) (made-bytes '(64 2))
			(char-be block_at 4) (char-be sample_at 4) (char-be 0 4)
			(made-text block 40)
			(char-be 8 4) (char-be 0 2) (made-bytes '(0 1 -1 127 -128 2 3 4)))
		(+ sample_at 20)))

(defq me_song (med-read (me-file "MMD0" 125 0 0)))
(assert-list-eq "its kind, tracks, orders and rows, speed, tempo, and the tracks' volumes" '("MMD0" 2 (0 0 0) (2) 5 125 (64 32))
	(map (# (. me_song :find %0)) '(:kind :channels :orders :rows :speed :tempo :chvols)))
;note 1 is C-1, and is 13 here
(defq me_cells (first (. me_song :find :patterns)))
(defun me-cells () (map (lambda ((row ch)) (made-cells me_cells row ch 2)) '((0 0) (0 1) (1 0) (1 1))))
(assert-list-eq "a cell of 3 bytes, its sample's fifth bit the top one of the note's, nothing, FFF cuts the note, its sample's sixth bit the one below, a command, and the lowest note"
	(list (list 37 0x12 +no_volume 0x0c 0x40) (list 0 0 +no_volume 0 0) (list +note_cut 0x21 +no_volume 0 0) (list 13 0 +no_volume 1 2)) (me-cells))
(defq me_cells (first (. (med-read (me-file "MMD1" 125 0 0)) :find :patterns)))
(assert-list-eq "cells of 4 bytes, and a cut" (list (list 37 2 +no_volume 0x0c 0x40) (list 0 0 +no_volume 0 0) (list +note_cut 1 +no_volume 0 0) (list 13 0 +no_volume 1 2)) (me-cells))

(bind '(me_ins me_none) (. me_song :find :instruments))
(defq me_smp (first (. me_song :find :samples)))
(assert-list-eq "one sample, the other is not there" '(1 1 0) (list (length (. me_song :find :samples)) (. me_ins :find :nsm) (. me_none :find :nsm)))
(assert-list-eq "its bytes" (map (# (* %0 256)) '(0 1 -1 127 -128 2 3 4)) (made-samples me_smp))
(assert-list-eq "its loop, of words, as bytes, its transpose and volume" '(2 6 34 40)
	(cat (list (. me_smp :find :loop_start) (. me_smp :find :loop_end)) (slice (first (. me_ins :find :subs)) 1 3)))
;a sample has three octaves of keys, those out of them play in the nearest
(assert-list-eq "a key of each octave, moved in" '(12 0 0 0 -12 -24)
	(map (# (second (elem-get (. me_ins :find :map) (* 12 %0)))) '(0 1 2 3 4 5)))

;as libxmp has a tempo
(assert-list-eq "10 speeds of the Soundtracker, and past them the tempo is, in beats what it says, of 8 channels one of ten, none faster, and none is none"
	'((195 20 11 125) (1 125) (179 99 99 0))
	(list (map (# (med-tempo %0 :nil :nil)) '(1 10 11 125)) (map (# (med-tempo %0 :t :nil)) '(1 125)) (map (# (med-tempo %0 :nil :t)) '(1 10 200 0))))

;a loop made good
(defun me-loop (from len)
	(defq s (med-sample "12345678" 0 8 from len :t :nil :nil :8))
	(list (. s :find :loop_start) (. s :find :loop_end)))
(assert-list-eq "past the end is cut back, starting past it is none, of nothing is none" '((4 8) (-1 8) (-1 8))
	(list (me-loop 4 100) (me-loop 8 4) (me-loop 2 0)))
(assert-list-eq "a map of 121 keys" '(121 (0 0) (0 120)) (progn (defq m (med-map (# %0))) (list (length m) (first m) (last m))))

(assert-list-eq "what is not one" '(:nil :nil :nil) (list (med-read "") (med-read (me-file "MMD9" 125 0 0))
	(med-read (slice (me-file "MMD0" 125 0 0) 0 800))))
