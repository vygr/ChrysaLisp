(report-header "Streams: mp4, a film of boxes read as a reel, its samples where the tables say")

(import "lib/media/mp4.inc")

;a box: its size, 4 bytes high first, its name, and what is in it
(defun m4-be (n byte_count)
	(apply (const cat) (map! (# (char (logand (>> n (* 8 (- byte_count 1 (!)))) 0xff))) '() 0 byte_count)))
(defun m4-box (name &rest parts)
	(defq body (apply (const cat) (cat (list "") parts)))
	(cat (m4-be (+ 8 (length body)) 4) name body))
(defun m4-full (name &rest parts)
	;a full box, version 0 and no flags before what is in it
	(apply (const m4-box) (cat (list name (m4-be 0 4)) parts)))

;the samples, each its own bytes, seven of them
(defq m4_samples (map! (lambda () (defq i (!)) (apply (const cat) (map! (lambda () (char (+ 65 i))) '() 0 (+ 10 (* i 7))))) '() 0 7))

(defun m4-moov (chunk_offsets wide &optional ctts edts)
	;a moov of one video track, 320 by 240, avc1, at 600 a second each
	;sample 20 of those, so 30 a second; samples 1 and 5 are keys; three
	;chunks of 3, 2 and 2 samples, at the offsets given
	(m4-box "moov"
		(m4-full "mvhd" (m4-be 0 8) (m4-be 600 4) (m4-be 140 4) (m4-be 0 80))
		(m4-box "trak"
			(m4-full "tkhd" (m4-be 0 76) (m4-be (<< 320 16) 4) (m4-be (<< 240 16) 4))
			(if edts edts "")
			(m4-box "mdia"
				(m4-full "mdhd" (m4-be 0 8) (m4-be 600 4) (m4-be 140 4) (m4-be 0 4))
				(m4-full "hdlr" (m4-be 0 4) "vide" (m4-be 0 12) "video" (char 0))
				(m4-box "minf"
					(m4-box "stbl"
						(m4-full "stsd" (m4-be 1 4)
							(m4-box "avc1" (m4-be 0 6) (m4-be 1 2) (m4-be 0 16) (m4-be 320 2) (m4-be 240 2)
								(m4-be 0x480000 4) (m4-be 0x480000 4) (m4-be 0 4) (m4-be 1 2) (m4-be 0 32)
								(m4-be 24 2) (m4-be 0xffff 2)
								(m4-box "avcC" "setup")))
						(m4-full "stts" (m4-be 1 4) (m4-be 7 4) (m4-be 20 4))
						(m4-full "stss" (m4-be 2 4) (m4-be 1 4) (m4-be 5 4))
						(if ctts ctts "")
						(m4-full "stsc" (m4-be 2 4) (m4-be 1 4) (m4-be 3 4) (m4-be 1 4) (m4-be 2 4) (m4-be 2 4) (m4-be 1 4))
						(m4-full "stsz" (m4-be 0 4) (m4-be 7 4)
							(apply (const cat) (map (# (m4-be (length %0) 4)) m4_samples)))
						(if wide
							(m4-full "co64" (m4-be (length chunk_offsets) 4)
								(apply (const cat) (map (# (m4-be %0 8)) chunk_offsets)))
							(m4-full "stco" (m4-be (length chunk_offsets) 4)
								(apply (const cat) (map (# (m4-be %0 4)) chunk_offsets))))))))))

(defun m4-file (moov_first wide)
	;ftyp, then moov and mdat in one order or the other. The chunks are
	;the samples 0 to 2, 3 and 4, and 5 and 6, in mdat, with a gap of junk
	;between them, so an offset that is out shows
	(defq ftyp (m4-box "ftyp" "isom" (m4-be 0 4) "isom")
		chunk_a (apply (const cat) (slice m4_samples 0 3)) chunk_b (cat (elem-get m4_samples 3) (elem-get m4_samples 4))
		chunk_c (cat (elem-get m4_samples 5) (elem-get m4_samples 6)) junk "#####"
		media (cat chunk_a junk chunk_b junk chunk_c)
		;mdat with a 64 bit size when wide, a size of 1 and 8 bytes more
		mdat_head (if wide (cat (m4-be 1 4) "mdat" (m4-be (+ 16 (length media)) 8)) (cat (m4-be (+ 8 (length media)) 4) "mdat"))
		size_moov (length (m4-moov '(0 0 0) wide))
		mdat_at (if moov_first (+ (length ftyp) size_moov) (length ftyp))
		media_at (+ mdat_at (length mdat_head))
		offsets (list media_at (+ media_at (length chunk_a) 5) (+ media_at (length chunk_a) 5 (length chunk_b) 5))
		moov (m4-moov offsets wide))
	(if moov_first (cat ftyp moov mdat_head media) (cat ftyp mdat_head media moov)))

(defun m4-read (reel)
	; (m4-read reel) -> (sample ...)
	(map! (# (mp4-packet reel (!))) '() 0 7))
(defq m4_plain (mp4-reel (string-stream (m4-file :nil :nil))))
(assert-list-eq "moov after mdat, as a camera writes it: its frames, size and codec, 30 a second from the times, the keys, and its setup, the avcC"
	'(7 320 240 "avc1" 30 (0 4) ("avcC" "setup"))
	(list (. m4_plain :find :frames) (. m4_plain :find :width) (. m4_plain :find :height) (. m4_plain :find :codec)
		(n2i (. m4_plain :find :rate)) (. m4_plain :find :keys) (first (. (. m4_plain :find :video) :find :config))))
(assert-list-eq "every packet its sample, from the chunk the tables say, moov first, as the web has it, and by 64 bit chunk offsets and an mdat with a 64 bit size"
	(list m4_samples m4_samples m4_samples)
	(list (m4-read m4_plain) (m4-read (mp4-reel (string-stream (m4-file :t :nil)))) (m4-read (mp4-reel (string-stream (m4-file :nil :t))))))

;B-frames: decoded I P B B P B B, every 20, and shown I B B P B B P. ctts
;says what to add to each time, in runs, version 0 unsigned, version 1
;signed, one less by 20, so some come before their time
(defun m4-ctts (version runs)
	(m4-box "ctts" (m4-be (<< version 24) 4) (m4-be (length runs) 4)
		(apply (const cat) (map (lambda ((count offset)) (cat (m4-be count 4) (m4-be (logand offset 0xffffffff) 4))) runs))))
(defun m4-shown (&optional ctts)
	; (m4-shown [ctts]) -> (shown ...)
	(. (mp4-reel (string-stream (cat (m4-box "ftyp" "isom") (m4-moov '(100 200 300) :nil ctts)))) :find :shown))
(assert-list-eq "shown in another order than decoded, by ctts version 0, by version 1, and with none, as decoded, every 20"
	'((20 80 40 60 140 100 120) (0 60 20 40 120 80 100) (0 20 40 60 80 100 120))
	(list (m4-shown (m4-ctts 0 '((1 20) (1 60) (2 0) (1 60) (2 0)))) (m4-shown (m4-ctts 1 '((1 0) (1 40) (2 -20) (1 40) (2 -20)))) (m4-shown)))

;an edit list: the film's time is 600 a second as the track's is, here
;an edit of nothing for 30, then from 40 of the track's own; version 1
;as well, 8 byte lengths and times, from 60
(defun m4-edts (version edits)
	(defq wide (if (= version 1) 8 4))
	(m4-box "edts" (m4-box "elst" (m4-be (<< version 24) 4) (m4-be (length edits) 4)
			(apply (const cat) (map (lambda ((span start))
						(cat (m4-be span wide) (m4-be (if (= wide 4) (logand start 0xffffffff) start) wide) (m4-be 0x10000 4))) edits)))))
(defun m4-begins (&optional edts)
	; (m4-begins [edts]) -> (start delay)
	(defq reel (mp4-reel (string-stream (cat (m4-box "ftyp" "isom") (m4-moov '(100 200 300) :nil :nil edts)))))
	(list (. reel :find :start) (. reel :find :delay)))
(assert-list-eq "where it begins, by its edit list, version 0 and version 1, and with none, from the start" '((40 30) (60 0) (0 0))
	(list (m4-begins (m4-edts 0 '((30 -1) (110 40)))) (m4-begins (m4-edts 1 '((140 60)))) (m4-begins)))

(assert-list-eq "a file with no moov is no reel, and a setup that is not avcC, with no host decoder for it, no codec" '(:nil :nil)
	(list (mp4-reel (string-stream (m4-box "ftyp" "isom"))) (mp4-codec m4_plain)))
(assert-true "an mp4 is a kind of reel" (some (# (eql (first %0) ".mp4")) *reel_kinds*))

;H.265 by the host's decoder, the machine's own hardware, where it has one, of
;8 and 10 bits, the same little picture: each frame is what it is by what is in
;it, not its bytes, one decoder and another are not the same to the bit once
;made pixels. Not all have one, and then there is nothing to see
(defun m4-green (canvas)
	;the mean of the green of a picture
	(defq out (string-stream (cat "")))
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(defq px (str out) n 0 sum 0 i 1)
	(while (< i (length px)) (setq sum (+ sum (code px 1 i)) n (inc n) i (+ i 412)))
	(/ sum (max 1 n)))
(each (lambda (name)
		(defq reel (mp4-reel (file-stream (cat "tests/streams/data/" name))) codec (mp4-codec reel))
		(assert-list-eq (cat "the reel of " name) '(320 180 "hvc1" 10)
			(list (. reel :find :width) (. reel :find :height) (. reel :find :codec) (length (. reel :find :times))))
		(cond
			(codec
				(defq first_green (m4-green (mp4-frame codec 0)) n 0 all :t)
				(while (< (++ n) 10) (setq all (and all (mp4-frame codec n))))
				;122 or 123 by each decoder there is, of either depth
				(assert-true (cat "every frame of " name " comes, one before is had again, and it is the picture that was made, its green is " (str first_green))
					(and all (mp4-frame codec 3) (< 116 first_green 129))))
			((test-skip (cat "the frames of " name) "this host has no decoder for it"))))
	'("hevc_8.mp4" "hevc_10.mp4"))
