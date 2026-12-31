(report-header "Streams: flac, lossless, our own decoder, each sample as it was coded")

(import "lib/media/flac.inc")

;each file coded by the reference flac from a source of samples, which
;comes back exactly. Of the samples one channel after another a frame at
;a time, how many, and their sum each by its place from 1, of the
;source: flac_lpc LPC at 16 bits, stereo; flac_24 LPC of order 32 at 24
;bits, one channel; flac_fixed the fixed predictors and frames of one
;number, its silence; flac_wasted 8 bit samples at 16, 8 bits a sample
;wasted; flac_verbatim noise, the samples as they are; flac_stereo the
;left and side, the right and side, and the mid and side; flac_quiet
;silence, its frames of 14 bytes, less than a header is read at
(defq fl_files '(("flac_lpc" 44100 2 16 22050 -7524371853)
		("flac_24" 48000 1 24 4800 -91223653820)
		("flac_fixed" 22050 2 16 11026 -609100600)
		("flac_wasted" 16000 1 16 3200 -151961600)
		("flac_verbatim" 44100 2 16 4410 209520494)
		("flac_stereo" 44100 2 16 26460 -5473313300)
		("flac_quiet" 44100 2 16 16384 0)))

(defun fl-walk (file)
	; (fl-walk file) -> (info frames count placed)
	;the frames one after another, (at bytes) each, and the samples' sum
	(defq s (load file) info (flac-info (file-stream file)) at (. info :find :start) frames (list)
		count 0 placed 0 nch (. info :find :channels))
	(while (and (< at (length s)) (defq got (flac-frame info (slice s at (min (length s) (+ at 65536))))))
		(bind '(chans used) got)
		(defq n (length (first chans)) places (reduce! (# (push %0 (!))) '() (nums) 0 n))
		;the place of sample j of channel c is count, of all before, then j by
		;the channels and c, from 1
		(each! (lambda (ch)
				(defq c (!) total (nums-sum ch))
				(setq placed (+ placed (* nch (nums-dot places ch)) (* (+ count c 1) total))))
			(list chans))
		(push frames (list at used))
		(setq count (+ count (* n nch)) at (+ at used)))
	(list info frames count placed))

(assert-list-eq "each file's rate, channels, bits, how many samples and their sum by place, each where it was, the source's" fl_files
	(map (lambda ((name &ignore))
			(bind '(info & count placed) (fl-walk (cat "tests/streams/data/" name ".flac")))
			(list name (. info :find :rate) (. info :find :channels) (. info :find :bps) count placed))
		fl_files))

;a file as a reel: each packet the frame the walk found, in order and by a
;seek, counted by STREAMINFO, none after the last
(each (lambda (name)
		(defq file (cat "tests/streams/data/" name ".flac") frames (second (fl-walk file)) reel (reel-open file) s (load file)
			frame (lambda (n) (bind '(at len) (elem-get frames n)) (slice s at (+ at len))) all (map! (const !) '() 0 (length frames)))
		(assert-list-eq (cat name ": its frames counted, those that are not it in order, and by a seek, and none after") (list (length frames) '() '() :nil)
			(list (. reel :find :frames) (filter (# (nql (reel-packet reel %0) (frame %0))) all)
				(filter (# (nql (reel-packet reel %0) (frame %0))) (cat (reverse all) (list 0))) (reel-packet reel (length frames)))))
	'("flac_fixed" "flac_quiet"))
