(report-header "Streams: aac, the sound of a film, our own decoder, against what was coded")

(import "lib/consts/numbers.inc")

(import "lib/media/mp4.inc")
(import "lib/media/aac.inc")
(defq +ac_1000 (n2d 1000) +ac_7500 (n2d 7500))

;the rates, a sine's peak, how many samples a level is of, and an
;HE-AAC sine's peak
(defq +rate_48k (n2d 48000) +rate_44k (n2d 44100) +sine_peak (n2d 8000) +rms_n (n2d 18000)
	+he_peak (n2d 1024))

;tone.m4a is half a second of 440 a second on the left and 660 on the
;right, 8000 high, at 48000, made AAC-LC by afconvert at 128 kbit/s. It
;starts after what its coder put first, 2112, which it says in metadata
;of iTunes', not an edit list
(defq ac_reel (mp4-reel (file-stream "tests/streams/data/tone.m4a"))
	ac_track (some (# (if (eql (. %0 :find :kind) "soun") %0)) (. ac_reel :find :tracks)))
(assert-true "a sound track" ac_track)
(mp4-tables ac_track)
(assert-list-eq "AAC-LC, 48000, stereo, by its esds" '(2 3 48000 2 :nil :nil) (aac-track-config ac_track))

(defq ac_decoder (aac-decoder (aac-track-config ac_track)) ac_stream (. ac_reel :find :stream)
	ac_left (list) ac_right (list) ac_bad 0)
(each! (lambda () (defq i (!)) (stream-seek ac_stream (elem-get (. ac_track :find :offsets) i) +from_start)
		(defq chans (catch (aac-decode ac_decoder (read-blk ac_stream (elem-get (. ac_track :find :sizes) i))) (progn (++ ac_bad) :t)))
		(when (list? chans)
			(each (# (push ac_left %0)) (first chans))
			(each (# (push ac_right %0)) (second chans)))) '() 0 (. ac_track :find :samples))
(assert-eq "every packet decodes" 0 ac_bad)

;each side against the tone it was, from the start the edit list says,
;a little in from either end: what was coded and what is heard, more than
;30dB apart
(defun ac-ratio (got hz)
	(defq start 2112 sig +double_0 err +double_0
		w (/ (* +double_2 +double_pi (n2d hz)) +rate_48k))
	(each! (lambda () (defq want (* +sine_peak (sin (* w (n2d (!))))) x (elem-get got (+ (!) start)))
			(setq sig (+ sig (* want want)) err (+ err (* (- x want) (- x want))))) '() 4800 19200)
	(/ sig err))
(assert-true "the left is the tone of 440 it was" (> (ac-ratio ac_left 440) +ac_1000))
(assert-true "the right is the tone of 660 it was" (> (ac-ratio ac_right 660) +ac_1000))

;he_aac.m4a is 0.6 seconds of 440 on the left and 660 on the right, 8192
;high, at 44100, the left with white noise above 9000 too, made HE-AAC by
;afconvert at 48 kbit/s: a core of AAC-LC at 22050, said by the sync
;extension of its config, and SBR in its fill elements, which makes the
;band above the core again of the band below. Of the second differences
;of the samples, which the 660 a second barely has, ffmpeg's decode gives
;9421 on the left and 55 on the right
(defq he_reel (mp4-reel (file-stream "tests/streams/data/he_aac.m4a"))
	he_track (some (# (if (eql (. %0 :find :kind) "soun") %0)) (. he_reel :find :tracks)))
(mp4-tables he_track)
(assert-list-eq "HE-AAC: a core at 22050, stereo, SBR, by its sync extension" '(2 7 22050 2 :t :nil) (aac-track-config he_track))
(defq he_decoder (aac-decoder (aac-track-config he_track)) he_stream (. he_reel :find :stream)
	he_left (list) he_right (list) he_sizes (list))
(each! (lambda (offset size) (stream-seek he_stream offset +from_start)
		(defq chans (aac-decode he_decoder (read-blk he_stream size)))
		(push he_sizes (length (first chans)))
		(push he_left (first chans))
		(push he_right (second chans))) (list (. he_track :find :offsets) (. he_track :find :sizes)) 0 (. he_track :find :samples))
(assert-true "HE-AAC: every packet 2048 samples a side, at 44100" (every (# (= %0 2048)) he_sizes))
(setq he_left (apply (const cat) he_left) he_right (apply (const cat) he_right))
(defun he-second (x)
	; (he-second samples) -> double
	;the rms of the second differences, from 6000 to 24000
	(defq a (slice x 5999 23999) b (slice x 6000 24000) c (slice x 6001 24001)
		d (nums-add (nums-sub c b) (nums-sub a b)))
	(sqrt (/ (nums-dot d d) +rms_n)))
(defun he-tone (x hz)
	; (he-tone samples hz) -> double
	;the level of a tone, from 6000 to 24000
	(defq w (/ (* +double_2 +double_pi (n2d hz)) +rate_44k) c +double_0 s +double_0)
	(each! (lambda (v)
			(defq a (* w (n2d (!))))
			(setq c (+ c (* v (cos a))) s (+ s (* v (sin a)))))
		(list x) 6000 24000)
	(/ (* +double_2 (sqrt (+ (* c c) (* s s)))) +rms_n))
(assert-true "HE-AAC: the left's 440 as it was coded" (< +ac_7500 (he-tone he_left 440) (const (n2d 8800))))
(assert-true "HE-AAC: the right's 660 as it was coded" (< +ac_7500 (he-tone he_right 660) (const (n2d 8800))))
(assert-true "HE-AAC: the left's band above the core made again, as ffmpeg makes it" (< +ac_7500 (he-second he_left) (const (n2d 11300))))
(assert-true "HE-AAC: the right with none made, it had none" (< (he-second he_right) (const (n2d 200))))

;he_ps.m4a is half a second of 440 on the left and 660 on the right, made
;HE-AAC v2 by afconvert at 24 kbit/s: a core of one channel, SBR, and
;parametric stereo, which makes the two of the one by how they differ
;band by band. Each side has its own tone and little of the other's, as
;ffmpeg makes them, 7618 and 302 on the left, 8211 and 375 on the right
(defq ps_reel (mp4-reel (file-stream "tests/streams/data/he_ps.m4a"))
	ps_track (some (# (if (eql (. %0 :find :kind) "soun") %0)) (. ps_reel :find :tracks)))
(mp4-tables ps_track)
(assert-list-eq "HE-AAC v2: a core of one channel, SBR and PS, by its sync extensions" '(2 7 22050 1 :t :t) (aac-track-config ps_track))
(defq ps_decoder (aac-decoder (aac-track-config ps_track)) ps_stream (. ps_reel :find :stream) ps_left (list) ps_right (list))
(each! (lambda (offset size) (stream-seek ps_stream offset +from_start)
		(defq chans (aac-decode ps_decoder (read-blk ps_stream size)))
		(push ps_left (first chans))
		(push ps_right (second chans))) (list (. ps_track :find :offsets) (. ps_track :find :sizes)) 0 (. ps_track :find :samples))
(setq ps_left (apply (const cat) ps_left) ps_right (apply (const cat) ps_right))
(assert-true "HE-AAC v2: two channels of the one" (and (= (length ps_left) (length ps_right)) (> (length ps_left) 30000)))
(assert-true "HE-AAC v2: the left's 440" (< (const (n2d 7000)) (he-tone ps_left 440) (const (n2d 8500))))
(assert-true "HE-AAC v2: the left with little of the right's 660" (< (he-tone ps_left 660) +ac_1000))
(assert-true "HE-AAC v2: the right's 660" (< +ac_7500 (he-tone ps_right 660) (const (n2d 9000))))
(assert-true "HE-AAC v2: the right with little of the left's 440" (< (he-tone ps_right 440) +ac_1000))

;windows.m4a is half a second of 440 on the left, and 660 on the right in
;bursts, on for 1440 samples of each 4800 by blocks of 1024, both 1024
;high, at 48000, made AAC-LC by ffmpeg's own coder at 96 kbit/s. The
;bursts give the right short windows where the left has a long one, so
;most of its pairs have no common window: no M/S, and each side read by
;its own bands. It starts 1024 in
(defq wi_reel (mp4-reel (file-stream "tests/streams/data/windows.m4a"))
	wi_track (some (# (if (eql (. %0 :find :kind) "soun") %0)) (. wi_reel :find :tracks)))
(mp4-tables wi_track)
(defq wi_decoder (aac-decoder (aac-track-config wi_track)) wi_stream (. wi_reel :find :stream)
	wi_left (list) wi_right (list) wi_bad 0)
(each! (lambda (offset size) (stream-seek wi_stream offset +from_start)
		(defq chans (catch (aac-decode wi_decoder (read-blk wi_stream size)) (progn (++ wi_bad) :t)))
		(when (list? chans)
			(push wi_left (first chans))
			(push wi_right (second chans)))) (list (. wi_track :find :offsets) (. wi_track :find :sizes)) 0 (. wi_track :find :samples))
(assert-eq "a pair without a common window: every packet decodes" 0 wi_bad)
(setq wi_left (apply (const cat) wi_left) wi_right (apply (const cat) wi_right))
(defun wi-ratio (got hz bursts)
	; (wi-ratio samples hz bursts) -> double
	;what was coded over what differs from it, the tone on in its bursts
	;if bursts
	(defq sig +double_0 err +double_0 w (/ (* +double_2 +double_pi (n2d hz)) +rate_48k))
	(each! (lambda () (defq want (* +he_peak (sin (* w (n2d (!))))) x (elem-get got (+ (!) 1024)))
			(and bursts (>= (% (* (/ (!) 1024) 1024) 4800) 1440) (setq want +double_0))
			(setq sig (+ sig (* want want)) err (+ err (* (- x want) (- x want))))) '() 2048 22528)
	(/ sig err))
(assert-true "a pair without a common window: the left's 440 as it was" (> (wi-ratio wi_left 440 :nil) +ac_1000))
(assert-true "a pair without a common window: the right's bursts of 660 as they were" (> (wi-ratio wi_right 660 :t) (const (n2d 100))))
