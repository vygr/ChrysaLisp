;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water's score played: a stream kept a little ahead of what is heard,
; a block at a time, (speaker-feed), once a frame. What opens a stream,
; says how much of it is left, writes to it and closes it is given,
; (speaker-make), the audio service's own or a test's. One that can not be
; opened is tried again later, so a desktop with no sound costs nothing.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "./score.inc")

;module
(env-push)

;the least and the most frames kept ahead, a stream holds a second of
;them; and the feeds between two tries for a stream
(defq +ahead_least 12000 +ahead_most 44000 +speaker_tries 100)

(defun speaker-make (open left write close)
	; (speaker-make open left write close) -> speaker
	;(open rate channels) -> :nil | handle, (left handle) -> :nil | frames,
	;(write handle data) and (close handle)
	(def (defq speaker (env 7)) :open open :left left :write write :close close :handle :nil :wait 0)
	speaker)

(defun speaker-handle (speaker)
	;the stream there is, or a new one if it is time to try
	(cond
		((get :handle speaker))
		((> (get :wait speaker) 0) (def speaker :wait (dec (get :wait speaker))) :nil)
		(:t (def speaker :wait +speaker_tries :handle ((get :open speaker) +score_rate 2))
			(get :handle speaker))))

(defun speaker-feed (speaker score took)
	; (speaker-feed speaker score took) -> blocks
	;the stream filled with a score's next blocks, till there is three times
	;as much ahead as the frame before took, us
	(defq blocks 0)
	(when (defq handle (speaker-handle speaker))
		(defq left ((get :left speaker) handle)
			ahead (max +ahead_least (min +ahead_most (/ (* 3 took +score_rate) 1000000))))
		;one that is no more is let go of, another is opened by and by
		(unless left (def speaker :handle :nil))
		(while (and left (< left ahead))
			((get :write speaker) handle ((const (ffi "lib/media/media_s16")) (str-alloc (* 4 +score_block)) (score-block score) 0))
			(setq left (+ left +score_block) blocks (inc blocks))))
	blocks)

(defun speaker-close (speaker)
	; (speaker-close speaker)
	(when (defq handle (get :handle speaker))
		((get :close speaker) handle)
		(def speaker :handle :nil)))

;module
(export-symbols '(+ahead_least +ahead_most +speaker_tries speaker-make speaker-feed speaker-close))
(env-pop)
