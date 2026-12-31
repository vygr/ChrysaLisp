(report-header "Sound: ADPCM, a block of Microsoft's and of IMA's worked out by the standard")
(import "lib/media/adpcm.inc")

;whole films' sound is in tests/lib/media/avi

(defun ap-bytes (vals)
	; (ap-bytes (num ...)) -> str
	(apply (const cat) (map (const char) vals)))

(defun ap-ints (chans)
	; (ap-ints (doubles ...)) -> ((num ...) ...)
	(map (# (map (const n2i) %0)) chans))

;the pairs of coefficients: samples a block, how many pairs, and them
(assert-list-eq "the pairs a format says, of one that says none, the seven every one has, and of one cut short of what it says" (list '(256 0 460 -208) 14 (adpcm-ms-coefs ""))
	(list (adpcm-ms-coefs (cat (char 500 2) (char 2 2) (char 256 2) (char 0 2) (char 460 2) (char -208 2)))
		(length (adpcm-ms-coefs "")) (adpcm-ms-coefs (cat (char 500 2) (char 2 2) (char 256 2)))))

(defun ap-ms-head (preds deltas firsts seconds)
	; (ap-ms-head preds deltas firsts seconds) -> str
	;a block's head, each a number a channel: which pair, the step, the
	;sample before and the one before that
	(cat (ap-bytes preds) (apply (const cat) (map (# (char %0 +short_size)) (cat deltas firsts seconds)))))

(defq ap_one '(50 100 116 148 260 222) ap_two '(900 1000 1100 488 1745 7482))
(assert-list-eq "Microsoft's, of two channels, a nibble each in turn, high first" (list ap_one ap_two)
	(ap-ints (adpcm-ms-block (cat (ap-ms-head '(0 1) '(16 100) '(100 1000) '(50 900)) (ap-bytes '(0x10 0x28 0x77 0xf7)))
		2 (adpcm-ms-coefs ""))))
(assert-list-eq "of one channel, on both sides" '((50 100 116 148) (50 100 116 148))
	(ap-ints (adpcm-ms-block (cat (ap-ms-head '(0) '(16) '(100) '(50)) (ap-bytes '(0x12))) 1 (adpcm-ms-coefs ""))))
(assert-list-eq "a pair there is not is the last there is" '((5 9 0) (6 8 0))
	(ap-ints (adpcm-ms-block (cat (ap-ms-head '(200 1) '(16 16) '(9 8) '(5 6)) (ap-bytes '(0x00))) 2 '(256 0 0 0))))
(assert-list-eq "a head alone is its two samples" '((50 100) (3 -4))
	(ap-ints (adpcm-ms-block (ap-ms-head '(0 0) '(16 16) '(100 -4) '(50 3)) 2 (adpcm-ms-coefs ""))))

;IMA's: the sample a block begins with, its step, then low nibble first
(defq ap_up '(0 -11 19 82 91 99 92 31 105) ap_down '(-100 -94 -84 -70 -55 -32 8 91 79))
(assert-list-eq "IMA's, of one channel" (list ap_up ap_up)
	(ap-ints (adpcm-ima-block (cat (char 0 2) (ap-bytes '(0 0 0x7f 0x07 0x80 0x4c))) 1)))
(assert-list-eq "of two, a word each in turn" (list ap_up ap_down)
	(ap-ints (adpcm-ima-block (cat (char 0 2) (ap-bytes '(0 0)) (char -100 2) (ap-bytes '(10 0
		0x7f 0x07 0x80 0x4c 0x21 0x43 0x65 0x87))) 2)))
(assert-list-eq "a step past the table is its last, and a sample is held to 16 bits"
	'(32000 32767 32767 32767 32767 -18018 -32768 -32768 -32768)
	(first (ap-ints (adpcm-ima-block (cat (char 32000 2) (ap-bytes '(255 0 0x77 0x00 0xff 0xff))) 1))))
(assert-list-eq "a word cut short is not read" '(7)
	(first (ap-ints (adpcm-ima-block (cat (char 7 2) (ap-bytes '(0 0 0x77 0x77 0x77))) 1))))

(assert-list-eq "PCM as 16 bits, low byte first, a frame cut short not read, 8 bits offset by 128 and moved up, one channel on both, and 24, its top two bytes"
	'(((1 300) (-2 -32768)) ((0 -32768 32512) (0 -32768 32512)) ((4660 -1) (4660 -1)))
	(list (ap-ints (adpcm-pcm (cat (char 1 2) (char -2 2) (char 300 2) (char -32768 2) (char 3 2)) 2 16))
		(ap-ints (adpcm-pcm (ap-bytes '(128 0 255)) 1 8))
		(ap-ints (adpcm-pcm (cat (char 0x123456 3) (char -1 3)) 1 24))))
