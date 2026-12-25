;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(report-header "Low Water: the score's stream kept ahead of what is heard")

(import "apps/games/low_water/speaker.inc")

;an audio service that is not there: what it was asked, and what it says
(defq asked (list) *stream* 77 *ahead* 0)
(defq speaker (speaker-make
		(lambda (rate channels) (push asked (list :open rate channels)) *stream*)
		(lambda (handle) *ahead*)
		(lambda (handle data) (push asked (list :write handle (length data) (code data 2 0))))
		(lambda (handle) (push asked (list :close handle))))
	score (score-make (lambda (name) name) (lambda (&ignore) (map! (# (fill (doubles) +score_block (const (n2d 300)))) '() 0 2))))
(defq asks (lambda (kind) (filter (# (eql (first %0) kind)) asked)))

(assert-eq "enough to be the least ahead" 11 (speaker-feed speaker score 0))
(assert-list-eq "a stream of two sides" '((:open 48000 2)) (asks :open))
(assert-true "whole blocks, of 16 bits a side" (every (# (= (third %0) (* 4 +score_block))) (asks :write)))
(assert-true "of the score" (> (last (last (asks :write))) 0))
(setq *ahead* +ahead_least)
(assert-eq "none when it is ahead" 0 (speaker-feed speaker score 0))
(assert-true "more ahead of a slow frame" (> (speaker-feed speaker score 200000) 10))
(setq *ahead* +ahead_most)
(assert-eq "but no more than a stream holds" 0 (speaker-feed speaker score 5000000))
(assert-eq "the one stream" 1 (length (asks :open)))

;the stream is lost, and there is no other
(setq *ahead* :nil *stream* :nil)
(assert-eq "nothing written to none" 0 (speaker-feed speaker score 0))
(times 50 (speaker-feed speaker score 0))
(assert-eq "not asked for each frame" 1 (length (asks :open)))
(times 100 (speaker-feed speaker score 0))
(assert-eq "but again by and by" 2 (length (asks :open)))
(speaker-close speaker)
(assert-eq "none to close" 0 (length (asks :close)))
(setq *stream* 78 *ahead* 0)
(times 101 (speaker-feed speaker score 0))
(assert-eq "played again" 78 (second (last (asks :write))))
(speaker-close speaker)
(assert-list-eq "and closed" '((:close 78)) (asks :close))
