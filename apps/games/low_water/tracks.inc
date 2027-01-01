;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water's tracks: a file of the score's, score/, an MP3 of a constant
; rate, read a block at a time from any sample, (track-block), so layers
; read together stay together, and one gone round has no seam. A coder
; puts +track_lead samples before the first of what it was given, and what
; is after its last is not read. A frame is decoded after the one before
; it; read from elsewhere, those it leans on are decoded first.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq *track_root* (path-to-file))

(import "lib/consts/numbers.inc")
(import "lib/media/mp3.inc")
(import "./score.inc")

;module
(env-push)

;the samples before the first, those of a frame, and the frames one leans on
(defq +track_lead 1105 +track_frame 1152 +track_before 4)

(defun track-open (name)
	; (track-open name) -> :nil | track
	;a file of the score's to be read, :nil if it is not there
	(when (and (defq stream (file-stream (cat *track_root* "score/" name ".mp3"))) (defq reel (mp3-reel stream)))
		(def (defq track (env 7)) :reel reel :decoder (mp3-decoder) :held -1 :pcm :nil)
		track))

(defun track-decode (track n)
	(defq packet (mp3-packet (get :reel track) n))
	(def track :held n :pcm (if packet (mp3-frame (get :decoder track) packet))))

(defun track-frame (track n)
	;the samples of a frame, with those it leans on before it if the one
	;before was not the last read
	(defq held (get :held track))
	(unless (= n held)
		(unless (= n (inc held))
			(def track :decoder (mp3-decoder))
			(each! (# (track-decode track (!))) '() (max 0 (- n +track_before)) n))
		(track-decode track n))
	(get :pcm track))

(defun track-block (track at size round)
	; (track-block track at length round) -> :nil | (left right)
	;a block of a track from sample at, on from its start if it is one that
	;goes round, of so many samples in all, else silence after its end
	(when track
		(defq out :nil left +score_block)
		(while (> left 0)
			(and round (>= at size) (setq at (- at size)))
			(defq from (+ at +track_lead) in (% from +track_frame) n (min left (- +track_frame in))
				pcm (if (< at size) (track-frame track (/ from +track_frame))))
			(if (< at size) (setq n (min n (- size at))))
			(defq part (if pcm (map (# (slice %0 in (+ in n))) pcm) (list (silence n) (silence n))))
			(setq out (if out (map (const cat) out part) part) left (- left n) at (+ at n)))
		out))

;module
(export-symbols '(track-open track-block))
(env-pop)
